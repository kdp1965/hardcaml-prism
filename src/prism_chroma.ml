open Core
module Cfg = Cfg
module Dsl = Dsl
module Tinyqv = Tinyqv
module Compile = Compile
module Emit = Emit
module Prism_core = Prism_core
module Fsm = Fsm
module Lockstep = Lockstep
module Verilog = Verilog

(* compile a chroma with the given cfg and write its four files; prints the listing *)
let run ?(dir = ".") ~cfg ~source (ch : _ Dsl.chroma) =
  let cfg = Cfg.load cfg in
  let c = Compile.compile cfg ch in
  Emit.write_all c ~dir ~source;
  print_string (Emit.lst c);
  Printf.printf "%s: %d states, CFG0 0x%08X, PINMUX 0x%06X -> %s/%s.{tab,py,c,lst}\n"
    ch.name (Array.length c.state_names) ch.ctrl_reg ch.pinmux_reg dir ch.name;
  (* the compiled table against the chroma's own FSM, in lockstep.
     PRISM_FAULT=row:bit flips one STEW bit first: a check of the checker *)
  let c =
    match Sys.getenv "PRISM_FAULT" with
    | None -> c
    | Some f ->
      (match String.split f ~on:':' with
       | [ r; b ] ->
         let r = int_of_string r and b = int_of_string b in
         let w = Compile.word cfg c.rows.(r) in
         w.(b) <- not w.(b);
         Printf.printf "FAULT injected: row %d bit %d flipped\n" r b;
         { c with rows = Array.mapi c.rows ~f:(fun i row -> if i = r then Compile.row_of_word cfg w else row) }
       | _ -> failwith "PRISM_FAULT=row:bit")
  in
  let r = Lockstep.check c in
  Printf.printf "lockstep: %d cycles, %d of %d states visited, %d mismatches%s\n"
    r.cycles r.states_seen (Array.length c.state_names) r.mismatches
    (match r.first with None -> "" | Some f -> "\n  FIRST " ^ f);
  if r.mismatches > 0 then exit 1
