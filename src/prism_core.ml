(* A Hardcaml model of the PRISM core's table executor, built from the cfg
   and the compiled STEW words: the state register, the input muxes, the
   decision-tree and conditional-output LUTs, the jump priority, the inc /
   loop_si mechanism (prism.v GEN_NEXT_SI and the loop_si block).  It is
   what the chroma's compiled table does, cycle by cycle, so a chroma's FSM
   model (Fsm) can be run in lockstep against it. *)

open Core
open Hardcaml
open Signal

type t =
  { si : Signal.t            (* the current state *)
  ; out : Signal.t           (* the output word driven this cycle *)
  ; cond : Signal.t          (* cond_out bits *)
  ; loop_valid : Signal.t
  ; loop_si : Signal.t
  }

let si_bits (cfg : Cfg.t) = Int.max 1 (Int.ceil_log2 cfg.states)

let create (cfg : Cfg.t) ~(words : bool array array) ~clock ~clear ~enable ~(inputs : Signal.t) : t =
  if width inputs <> Cfg.n_inputs cfg then failwithf "Prism_core: %d inputs expected" (Cfg.n_inputs cfg) ();
  let sb = si_bits cfg in
  let spec = Reg_spec.create ~clock ~clear () in
  let si = wire sb in
  let loop_valid = wire 1 in
  let loop_si = wire sb in
  (* the table as a ROM of constants, read by the current state *)
  let row_const w = of_bit_string (String.init (Array.length w) ~f:(fun i -> if w.(Array.length w - 1 - i) then '1' else '0')) in
  let stew = mux si (Array.to_list (Array.map words ~f:row_const)) in
  let field pos = concat_lsb (List.map pos ~f:(bit stew)) in
  let inc = field cfg.inc_pos in
  let muxsel = field cfg.mux_pos in
  let input_bits = bits_lsb inputs in
  let mux_val m = mux (select muxsel (((m + 1) * cfg.mux_size) - 1) (m * cfg.mux_size)) input_bits in
  let mux_vals = Array.init cfg.mux_count ~f:mux_val in
  let lut_out (c : Cfg.component) lutbits =
    let idx = concat_lsb (List.map c.wires ~f:(fun w -> mux_vals.(cfg.wiremap.(w)))) in
    mux idx (bits_lsb lutbits)
  in
  let n_trees = Cfg.n_trees cfg in
  let matches = List.mapi cfg.trees ~f:(fun t c -> lut_out c (field (List.nth_exn cfg.lut_pos t))) in
  let jumps = List.map cfg.jmp_pos ~f:(fun p -> uresize (field p) sb) in
  let outs = List.map cfg.out_pos ~f:field in
  let conds = List.mapi cfg.conds ~f:(fun k c -> lut_out c (field (List.nth_exn cfg.lut_pos (n_trees + k)))) in
  let any_match = reduce ~f:( |: ) matches in
  (* no match: inc -> si + 1, else loop_valid -> loop_si, else stay *)
  let nomatch_si = mux2 inc (si +:. 1) (mux2 loop_valid loop_si si) in
  let next_si, out =
    List.fold_right (List.zip_exn matches (List.zip_exn jumps (List.take outs n_trees)))
      ~init:(nomatch_si, List.last_exn outs)
      ~f:(fun (m, (j, o)) (acc_si, acc_out) -> (mux2 m j acc_si, mux2 m o acc_out))
  in
  let set_loop = inc &: ~:loop_valid &: ~:any_match in
  loop_valid <== reg spec ~enable (mux2 any_match gnd (mux2 set_loop vdd loop_valid));
  loop_si <== reg spec ~enable (mux2 set_loop si loop_si);
  si <== reg spec ~enable next_si;
  { si; out; cond = concat_lsb conds; loop_valid; loop_si }
