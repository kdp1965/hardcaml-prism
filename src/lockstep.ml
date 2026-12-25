(* Run the compiled table (Prism_core on the words) and the chroma's FSM
   (Fsm) side by side in Cyclesim under random inputs; any cycle where the
   state, the output word or cond_out differ is a compiler bug. *)

open Core
open Hardcaml

type result = { cycles : int; mismatches : int; first : string option; states_seen : int }

let check ?(cycles = 20000) ?(seed = 1) ?(flip = 0.3) (c : _ Compile.compiled) : result =
  let cfg = c.cfg in
  let open Signal in
  let clock = input "clock" 1 and clear = input "clear" 1 in
  let inputs = concat_lsb (List.init (Cfg.n_inputs cfg) ~f:Tinyqv.input) in
  let words = Array.map c.rows ~f:(Compile.word cfg) in
  let core = Prism_core.create cfg ~words ~clock ~clear ~enable:vdd ~inputs in
  let fsm = Fsm.create cfg c.chroma ~clock ~clear ~enable:vdd in
  let circuit =
    Circuit.create_exn ~name:"lockstep"
      [ output "core_si" core.si; output "core_out" core.out; output "core_cond" core.cond
      ; output "fsm_si" fsm.state; output "fsm_out" fsm.out; output "fsm_cond" fsm.cond ]
  in
  let sim = Cyclesim.create circuit in
  let in_ports = Array.init (Cfg.n_inputs cfg) ~f:(fun k -> Cyclesim.in_port sim (Tinyqv.input_name k)) in
  let port n = Cyclesim.out_port ~clock_edge:Before sim n in
  let core_si = port "core_si" and core_out = port "core_out" and core_cond = port "core_cond" in
  let fsm_si = port "fsm_si" and fsm_out = port "fsm_out" and fsm_cond = port "fsm_cond" in
  let clr = Cyclesim.in_port sim "clear" in
  clr := Bits.vdd;
  Cyclesim.cycle sim;
  clr := Bits.gnd;
  let rng = Random.State.make [| seed |] in
  let mismatches = ref 0 and first = ref None in
  let seen = Hash_set.create (module Int) in
  for cyc = 1 to cycles do
    Array.iter in_ports ~f:(fun p -> if Float.(Random.State.float rng 1.0 < flip) then p := Bits.of_int ~width:1 (Random.State.int rng 2));
    Cyclesim.cycle sim;
    Hash_set.add seen (Bits.to_int !core_si);
    if not (Bits.equal !core_si !fsm_si && Bits.equal !core_out !fsm_out && Bits.equal !core_cond !fsm_cond) then begin
      incr mismatches;
      if Option.is_none !first then
        first := Some (sprintf "cycle %d: core state %d out %06x cond %x, fsm state %d out %06x cond %x"
                         cyc (Bits.to_int !core_si) (Bits.to_int !core_out) (Bits.to_int !core_cond)
                         (Bits.to_int !fsm_si) (Bits.to_int !fsm_out) (Bits.to_int !fsm_cond))
    end
  done;
  { cycles; mismatches = !mismatches; first = !first; states_seen = Hash_set.length seen }
