(* The TinyQV PRISM shard as the chroma author sees it: the 32 named
   inputs, the 21 named outputs, the two conditional outputs, CFG0 and the
   pin mux.  Signal names carry the input number so the compiler can map a
   wire back to a mux select. *)

open Hardcaml
open Dsl

let input_name k = Printf.sprintf "in%d" k

(* one wire per input number, shared by every circuit built from a chroma
   (the compiler's probes, the FSM model and the core model) *)
let input_wires : (int, Signal.t) Hashtbl.t = Hashtbl.create 32
let input k =
  match Hashtbl.find_opt input_wires k with
  | Some w -> w
  | None -> let w = Signal.input (input_name k) 1 in Hashtbl.add input_wires k w; w

(* "in17" -> 17 *)
let index_of_input_name n = Core.Int.of_string (Core.String.chop_prefix_exn n ~prefix:"in")

type inputs =
  { pin_in : Signal.t array      (* 0-6 *)
  ; shift_data : Signal.t        (* 7 *)
  ; host_in0 : Signal.t          (* 8 *)
  ; host_in1 : Signal.t          (* 9 *)
  ; count1_term : Signal.t       (* 10 *)
  ; count2_cmp : Signal.t        (* 11 *)
  ; latched_in0 : Signal.t       (* 12 *)
  ; latched_in1 : Signal.t       (* 13 *)
  ; shift_term : Signal.t        (* 14 *)
  ; count2_eq_comm : Signal.t    (* 15 *)
  ; slot : Signal.t array        (* 16-19 (in_prev by default) *)
  ; fifo_e : Signal.t            (* 20 own FIFO empty (CFG1 selectable) *)
  ; fifo_f : Signal.t            (* 21 own FIFO full *)
  ; crc_ok : Signal.t            (* 22 *)
  ; count1_wrap : Signal.t       (* 23 *)
  ; sema_in : Signal.t           (* 24 *)
  ; other_halted : Signal.t      (* 25 *)
  ; fifo_b_e : Signal.t          (* 26 FIFO B empty / neighbour pin_out[1] *)
  ; fifo_b_f : Signal.t          (* 27 FIFO B full / neighbour pin_out[2] *)
  ; slot_hi : Signal.t array     (* 28-31: timer2 tick, count3 >= limit, stuff dropped/holding, stuff due *)
  ; raw : Signal.t array         (* all 32 by number *)
  }

let inputs () =
  let raw = Array.init 32 input in
  { pin_in = Array.sub raw 0 7
  ; shift_data = raw.(7)
  ; host_in0 = raw.(8)
  ; host_in1 = raw.(9)
  ; count1_term = raw.(10)
  ; count2_cmp = raw.(11)
  ; latched_in0 = raw.(12)
  ; latched_in1 = raw.(13)
  ; shift_term = raw.(14)
  ; count2_eq_comm = raw.(15)
  ; slot = Array.sub raw 16 4
  ; fifo_e = raw.(20)
  ; fifo_f = raw.(21)
  ; crc_ok = raw.(22)
  ; count1_wrap = raw.(23)
  ; sema_in = raw.(24)
  ; other_halted = raw.(25)
  ; fifo_b_e = raw.(26)
  ; fifo_b_f = raw.(27)
  ; slot_hi = Array.sub raw 28 4
  ; raw
  }

let input_names =
  [| "pin_in0"; "pin_in1"; "pin_in2"; "pin_in3"; "pin_in4"; "pin_in5"; "pin_in6"; "shift_data"
   ; "host_in0"; "host_in1"; "count1_term"; "count2_cmp"; "latched_in0"; "latched_in1"; "shift_term"
   ; "count2_eq_comm"; "slot16"; "slot17"; "slot18"; "slot19"; "fifo_e"; "fifo_f"; "crc_ok"
   ; "count1_wrap"; "sema_in"; "other_halted"; "fifo_b_e"; "fifo_b_f"; "slot28"; "slot29"; "slot30"; "slot31" |]

type outputs =
  { pin_out : output array       (* 0-3 *)
  ; latch : output               (* 4 OUT_LATCH *)
  ; fifo_op : output             (* 5 OUT_FIFO_WR_RD: push (RX) / pop (TX) *)
  ; count1_step : output         (* 6 OUT_COUNT1_INC_DEC *)
  ; count1_load : output         (* 7 OUT_COUNT1_CLEAR_LOAD *)
  ; shift : output               (* 8 OUT_SHIFT *)
  ; count2_inc : output          (* 9 *)
  ; count2_dec : output          (* 10 *)
  ; count3 : output              (* 11 OUT_COUNT3 *)
  ; crc_clear : output           (* 12 *)
  ; crc_update : output          (* 13 *)
  ; host_irq : output            (* 14 *)
  ; sema_clear : output          (* 15 OUT_SEMA_CLEAR / OUT_FIFO_PUSH_POP (FIFO B select) *)
  ; comm_load : output           (* 16 *)
  ; load_crc : output            (* 17 *)
  ; k_sel0 : output              (* 18 *)
  ; sema_set : output            (* 19 OUT_SEMA_SET / OUT_FLAG2 *)
  ; k_sel1 : output              (* 20 *)
  ; cond_out0 : output
  ; cond_out1 : output
  }

let outputs =
  { pin_out = Array.init 4 (fun k -> Static k)
  ; latch = Static 4
  ; fifo_op = Static 5
  ; count1_step = Static 6
  ; count1_load = Static 7
  ; shift = Static 8
  ; count2_inc = Static 9
  ; count2_dec = Static 10
  ; count3 = Static 11
  ; crc_clear = Static 12
  ; crc_update = Static 13
  ; host_irq = Static 14
  ; sema_clear = Static 15
  ; comm_load = Static 16
  ; load_crc = Static 17
  ; k_sel0 = Static 18
  ; sema_set = Static 19
  ; k_sel1 = Static 20
  ; cond_out0 = Cond 0
  ; cond_out1 = Cond 1
  }

let output_names =
  [| "pin_out0"; "pin_out1"; "pin_out2"; "pin_out3"; "latch"; "fifo_op"; "count1_step"; "count1_load"
   ; "shift"; "count2_inc"; "count2_dec"; "count3"; "crc_clear"; "crc_update"; "host_irq"
   ; "sema_clear"; "comm_load"; "load_crc"; "k_sel0"; "sema_set"; "k_sel1" |]

(* ---- CFG0 ----------------------------------------------------------- *)

module Cfg0 = struct
  type shift_dir = Msb_first | Lsb_first
  type in_sync = Two_flops | One_flop | Raw
  type crc_mode = Crc_off | Crc8 | Crc16 | Crc32
  type fifo_dir = Rx | Tx
  type crc_src = Shifter_input | Shifter_output

  type t =
    { shift_in_sel : int        (* 1:0 *)
    ; mshift_en : bool          (* 2 *)
    ; comm_rom : bool           (* 3 *)
    ; count1_comm : bool        (* 4 *)
    ; cnt_acc8 : bool           (* 5 *)
    ; clr_not_load : bool       (* 6 *)
    ; latch_in_out : bool       (* 7 *)
    ; shift_en : bool           (* 8 *)
    ; shift_dir : shift_dir     (* 9 *)
    ; shift_wide : bool         (* 10 *)
    ; count32 : bool            (* 11 *)
    ; count3_en : bool          (* 12 *)
    ; latch_en : bool           (* 13 *)
    ; count_up : bool           (* 14 *)
    ; wrap_preload : bool       (* 15 *)
    ; shift_load_one : bool     (* 16 *)
    ; comm_load_one : bool      (* 17 *)
    ; in_sync : in_sync         (* 19:18 *)
    ; crc_mode : crc_mode       (* 21:20 *)
    ; crc_reflect : bool        (* 22 *)
    ; fifo_dir : fifo_dir       (* 23 *)
    ; sema_set_wins : bool      (* 24 *)
    ; crc_init_ones : bool      (* 25 *)
    ; crc_xor_out : bool        (* 26 *)
    ; crc_src : crc_src         (* 27 *)
    ; shift_in_cond : bool      (* 28 *)
    ; flag_latch : bool         (* 29 *)
    ; comm_load_k : bool        (* 30 *)
    ; fifo_sram : bool          (* 31 *)
    }

  let default =
    { shift_in_sel = 0; mshift_en = false; comm_rom = false; count1_comm = false; cnt_acc8 = false
    ; clr_not_load = false; latch_in_out = false; shift_en = false; shift_dir = Msb_first
    ; shift_wide = false; count32 = false; count3_en = false; latch_en = false; count_up = false
    ; wrap_preload = false; shift_load_one = false; comm_load_one = false; in_sync = Two_flops
    ; crc_mode = Crc_off; crc_reflect = false; fifo_dir = Rx; sema_set_wins = false
    ; crc_init_ones = false; crc_xor_out = false; crc_src = Shifter_input; shift_in_cond = false
    ; flag_latch = false; comm_load_k = false; fifo_sram = false }

  let to_int t =
    let b v pos = if v then 1 lsl pos else 0 in
    (t.shift_in_sel land 3)
    lor b t.mshift_en 2 lor b t.comm_rom 3 lor b t.count1_comm 4 lor b t.cnt_acc8 5
    lor b t.clr_not_load 6 lor b t.latch_in_out 7 lor b t.shift_en 8
    lor b (match t.shift_dir with Lsb_first -> true | Msb_first -> false) 9
    lor b t.shift_wide 10 lor b t.count32 11 lor b t.count3_en 12 lor b t.latch_en 13
    lor b t.count_up 14 lor b t.wrap_preload 15 lor b t.shift_load_one 16 lor b t.comm_load_one 17
    lor ((match t.in_sync with Two_flops -> 0 | One_flop -> 1 | Raw -> 2) lsl 18)
    lor ((match t.crc_mode with Crc_off -> 0 | Crc8 -> 1 | Crc16 -> 2 | Crc32 -> 3) lsl 20)
    lor b t.crc_reflect 22
    lor b (match t.fifo_dir with Tx -> true | Rx -> false) 23
    lor b t.sema_set_wins 24 lor b t.crc_init_ones 25 lor b t.crc_xor_out 26
    lor b (match t.crc_src with Shifter_output -> true | Shifter_input -> false) 27
    lor b t.shift_in_cond 28 lor b t.flag_latch 29 lor b t.comm_load_k 30 lor b t.fifo_sram 31
end

(* ---- PINMUX: uo_out[7:1], 3 bits per pin, 7 = not driven ------------- *)

module Pinmux = struct
  type source =
    | Pin_out of int      (* 0-3 *)
    | Cond_out of int     (* 4-5 *)
    | Shift_bit           (* 6 *)
    | Off                 (* 7 *)

  let code = function
    | Pin_out k -> k
    | Cond_out k -> 4 + k
    | Shift_bit -> 6
    | Off -> 7

  (* [(uo_out pin, source); ...]; unlisted pins are Off.  Pins 1..7 are the
     21-bit PINMUX; pin 0 (TinyQV's UART TX pin, which the VGA chromas take
     over) is the field at bits 23:21 and is written only when listed *)
  let to_int (pins : (int * source) list) =
    List.fold_left
      (fun acc (pin, src) ->
         if pin < 0 || pin > 7 then failwith "Pinmux: uo_out pins 0..7 only";
         let sh = if pin = 0 then 21 else 3 * (pin - 1) in
         acc land lnot (7 lsl sh) lor (code src lsl sh))
      0x1FFFFF pins
end
