(* The output files, in the formats yosys-prism writes so the existing
   tests, firmware and tools consume them unchanged: .tab (one hex STEW per
   state), .py / .c (32-bit words, the highest state first, plus CFG0 and
   PINMUX), .lst (the human listing). *)

open Core
open Compile

let header ~comment_open ~comment_close (c : _ compiled) ~source =
  sprintf "%s\n==============================================================\nPRISM Downloadable Configuration\n\nInput:    %s\nConfig:   %s\n==============================================================\n%s\n"
    comment_open source c.cfg.file comment_close

let tab (c : _ compiled) =
  Array.to_list c.rows |> List.map ~f:(fun r -> hex_of_word (word c.cfg r)) |> String.concat ~sep:"\n" |> fun s -> s ^ "\n"

let rows_hi_first (c : _ compiled) =
  Array.to_list c.rows |> List.rev
  |> List.map ~f:(fun r -> "   " ^ String.concat ~sep:", " (List.map (words32_of_word (word c.cfg r)) ~f:(sprintf "0x%08x")) ^ ", \n")
  |> String.concat

let py (c : _ compiled) ~source =
  let n = c.chroma.name in
  header ~comment_open:"'''" ~comment_close:"'''" c ~source
  ^ sprintf "%s = [\n%s]\n%s_ctrlReg = 0x%08X\n%s_pinmuxReg = 0x%08X\n" n (rows_hi_first c) n c.chroma.ctrl_reg n c.chroma.pinmux_reg

let c_file (c : _ compiled) ~source =
  let n = c.chroma.name in
  let nwords = c.cfg.states * (c.cfg.stew_size / 32) in
  header ~comment_open:"/*" ~comment_close:"*/" c ~source
  ^ sprintf "\n#include <stdint.h>\n\nconst uint32_t %s[] =\n{\n%s\n};\nconst uint32_t %s_count   = %d;\nconst uint32_t %s_width   = %d;\nconst uint32_t %s_ctrlReg = 0x%08X;\nconst uint32_t %s_pinmuxReg = 0x%08X;\n"
    n (rows_hi_first c) n nwords n c.cfg.stew_size n c.chroma.ctrl_reg n c.chroma.pinmux_reg

let lst (c : _ compiled) =
  let cfg = c.cfg in
  let nt = Cfg.n_trees cfg and nc = Cfg.n_conds cfg in
  let out_w = (Cfg.n_outputs cfg + 3) / 4 in
  let cols =
    [ ("ST", 2) ]
    @ List.init cfg.mux_count ~f:(fun m -> (sprintf "Mux%d" m, 4))
    @ [ ("Inc", 3) ]
    @ List.init nt ~f:(fun t -> (sprintf "Jmp%c" (Char.of_int_exn (65 + t)), 4))
    @ List.init nt ~f:(fun t -> (sprintf "Out%c" (Char.of_int_exn (65 + t)), out_w))
    @ [ ("Out", out_w) ]
    @ List.init (nt + nc) ~f:(fun t -> (sprintf "Cfg%c" (Char.of_int_exn (65 + t)), 4))
    @ [ ("STEW", cfg.stew_size / 4) ]
  in
  let widths = List.map cols ~f:(fun (h, w) -> Int.max w (String.length h)) in
  let sep = "+" ^ String.concat (List.map widths ~f:(fun w -> String.make (w + 2) '-' ^ "+")) in
  let line cells = "|" ^ String.concat (List.map2_exn widths cells ~f:(fun w s -> sprintf " %*s |" w s)) in
  let hdr = line (List.map cols ~f:fst) in
  let body = Array.to_list c.rows |> List.mapi ~f:(fun i r ->
    let lut_w t = (1 lsl (if t < nt then (List.nth_exn cfg.trees t).lut_size else (List.nth_exn cfg.conds (t - nt)).lut_size)) / 4 in
    line ([ sprintf "%x" i ]
          @ Array.to_list (Array.map r.mux ~f:(sprintf "%02x"))
          @ [ (if r.inc then "1" else "0") ]
          @ Array.to_list (Array.map r.jmp ~f:(sprintf "%02x"))
          @ Array.to_list (Array.map r.out ~f:(sprintf "%0*x" out_w))
          @ Array.to_list (Array.mapi r.lut ~f:(fun t v -> sprintf "%0*x" (Int.max 1 (lut_w t)) v))
          @ [ hex_of_word (word cfg r) ])) in
  String.concat ~sep:"\n" ([ sep; hdr; sep ] @ body @ [ sep ]) ^ "\n"

let write_all (c : _ compiled) ~dir ~source =
  let n = c.chroma.name in
  Out_channel.write_all (dir ^/ n ^ ".tab") ~data:(tab c);
  Out_channel.write_all (dir ^/ n ^ ".py") ~data:(py c ~source);
  Out_channel.write_all (dir ^/ n ^ ".c") ~data:(c_file c ~source);
  Out_channel.write_all (dir ^/ n ^ ".lst") ~data:(lst c)
