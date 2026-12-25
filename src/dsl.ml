(* The chroma description language: Hardcaml signals for the conditions and
   output values, a tiny statement language for the per-state body.

   Inputs are 1-bit Hardcaml input wires named after the PRISM input they
   stand for; any Hardcaml expression over them is a legal condition, the
   compiler evaluates it to a truth table.  Outputs are named slots: static
   outputs must hold a constant along every path of a state (they are driven
   from the state's output words), the conditional outputs may be any
   function of the inputs that fits their LUT. *)

open Core
open Hardcaml

type output =
  | Static of int    (* out_data bit *)
  | Cond of int      (* cond_out bit *)
[@@deriving sexp_of, compare, equal]

type 's stmt =
  | Set of output * Signal.t
  | Next of 's
  | Inc                              (* the hardware's inc: the next row, and when that row then
                                        matches nothing the machine returns here (loop_si); the
                                        yosys-prism dialect's "else next_state = <next state>" *)
  | If of Signal.t * 's stmt list * 's stmt list

let ( <-- ) o v = Set (o, v)
let set o = Set (o, Signal.vdd)        (* drive the output 1 this cycle *)
let clear o = Set (o, Signal.gnd)      (* back to 0 (undo a global default) *)
let next s = Next s
let inc = Inc
let if_ c t e = [ If (c, t, e) ]
let elif = if_
let when_ c t = [ If (c, t, []) ]

(* A chroma is parametrised by its state type: a plain enumeration whose
   declaration order is the state numbering (state 0 is the reset state). *)
module type State = sig
  type t [@@deriving sexp_of, compare, enumerate]
end

type 's chroma =
  { name : string
  ; states : (module State with type t = 's)
  ; ctrl_reg : int
  ; pinmux_reg : int
  ; globals : 's stmt list          (* run before every state's body (the defaults) *)
  ; body : 's -> 's stmt list
  ; default_next : 's               (* where the undefined rows jump (the `default:` arm) *)
  }
