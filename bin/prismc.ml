(* prismc: compile a Verilog chroma (the yosys-prism dialect) to its PRISM
   table with the Hardcaml toolchain.

     prismc <chroma.v> [tinyqv32.cfg] [outdir]

   Writes <outdir>/<module>.{tab,py,c,lst}, prints the listing, the
   warnings (a localparam that disagrees with the case order, ...) and the
   lockstep check of the table against the chroma's own FSM. *)

open Core

let () =
  let argv = Sys.get_argv () in
  if Array.length argv < 2 then (eprintf "usage: prismc <chroma.v> [cfg] [outdir]\n"; exit 2);
  let file = argv.(1) in
  let cfg = if Array.length argv > 2 then argv.(2) else "tinyqv32.cfg" in
  let dir = if Array.length argv > 3 then argv.(3) else "." in
  match Prism_chroma.Verilog.load file with
  | exception Prism_chroma.Verilog.Parse_error msg -> eprintf "%s: parse error: %s\n" file msg; exit 1
  | exception Prism_chroma.Compile.Error msg -> eprintf "%s: %s\n" file msg; exit 1
  | l ->
    List.iter l.warnings ~f:(fun w -> printf "WARNING %s\n" w);
    (try Prism_chroma.run ~cfg ~dir ~source:(Filename.basename file) l.chroma
     with Prism_chroma.Compile.Error msg -> eprintf "%s: %s\n" file msg; exit 1)
