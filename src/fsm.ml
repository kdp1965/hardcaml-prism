(* The chroma as a plain Hardcaml FSM: the reference the compiled table is
   checked against.  The same symbolic evaluation the compiler uses turns
   every state's body into next-state and output expressions over the
   shared input wires; a state register selects among them.  No PRISM
   encoding (trees, muxes, LUTs, the compiler's own inc choices) enters
   here: this is what the author wrote.  The one hardware notion it has is
   the dialect's explicit `inc`, whose auto-loop is part of its meaning. *)

open Core
open Hardcaml
open Signal
open Dsl

type t =
  { state : Signal.t
  ; out : Signal.t
  ; cond : Signal.t
  }

let create (type s) (cfg : Cfg.t) (ch : s chroma) ~clock ~clear ~enable : t =
  let module S = (val ch.states : State with type t = s) in
  let all = S.all in
  let index s = fst (List.findi_exn all ~f:(fun _ x -> S.compare x s = 0)) in
  let sb = Prism_core.si_bits cfg in
  let n_out = Cfg.n_outputs cfg and n_cond = Cfg.n_conds cfg in
  let spec = Reg_spec.create ~clock ~clear () in
  let state = wire sb in
  (* the dialect's `inc`: the hardware's auto-loop.  An inc goes to the next
     row and, unless a chain is already open, remembers this row; a row that
     matches nothing returns to the remembered one while a chain is open;
     any explicit jump closes it *)
  let loop_valid = wire 1 and loop_si = wire sb in
  let env0 = { Compile.outs = Int.Map.empty; conds = Int.Map.empty; nxt = None } in
  let of_env (env : _ Compile.env) =
    let out = concat_lsb (List.init n_out ~f:(fun k -> Option.value (Map.find env.outs k) ~default:gnd)) in
    let cond = concat_lsb (List.init n_cond ~f:(fun k -> Option.value (Map.find env.conds k) ~default:gnd)) in
    let nx = Option.value env.nxt ~default:(of_int ~width:Compile.state_width Compile.stay_marker) in
    let is_stay = nx ==:. Compile.stay_marker and is_inc = nx ==:. Compile.inc_marker in
    let nomatch = mux2 loop_valid loop_si state in
    let next = mux2 is_stay nomatch (mux2 is_inc (state +:. 1) (uresize nx sb)) in
    let jump = ~:is_stay &: ~:is_inc in
    (next, out, cond, is_inc, jump)
  in
  let per_state = List.map all ~f:(fun s -> of_env (Compile.eval ~index env0 (ch.globals @ ch.body s))) in
  (* the rows the chroma does not define behave as the default arm *)
  let dflt =
    let env = Compile.eval ~index env0 ch.globals in
    of_env { env with nxt = Some (of_int ~width:Compile.state_width (index ch.default_next)) }
  in
  let cases = per_state @ List.init (cfg.states - List.length all) ~f:(fun _ -> dflt) in
  let pick f = mux state (List.map cases ~f) in
  let next = pick (fun (n, _, _, _, _) -> n) in
  let is_inc = pick (fun (_, _, _, i, _) -> i) and jump = pick (fun (_, _, _, _, j) -> j) in
  state <== reg spec ~enable next;
  let open_chain = is_inc &: ~:loop_valid in
  loop_valid <== reg spec ~enable (mux2 jump gnd (mux2 open_chain vdd loop_valid));
  loop_si <== reg spec ~enable (mux2 open_chain state loop_si);
  let pick f = mux state (List.map cases ~f) in
  { state; out = pick (fun (_, o, _, _, _) -> o); cond = pick (fun (_, _, c, _, _) -> c) }
