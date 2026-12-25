(* From a chroma description to STEW words.

   For every state the body is evaluated symbolically into one Hardcaml
   expression per output and one for the next state, over the inputs the
   state reads.  The inputs are then enumerated (at most as many as the
   machine has muxes) and every input assignment yields (next state, static
   outputs): the distinct behaviours are the legs.  The behaviour that stays
   in the state is the default output word; a behaviour that goes to the next
   declared state when nothing else matches is the inc leg; the rest are
   decision trees, each needing a LUT over the inputs its indicator depends
   on (earlier trees are don't-cares for later ones, the hardware gives tree
   0 priority).  The muxes are assigned by a small search over the wiring
   the cfg describes (which muxes each tree and conditional LUT can read). *)

open Core
open Hardcaml
open Dsl

exception Error of string

let error fmt = Printf.ksprintf (fun s -> raise (Error s)) fmt

(* ---- a state's symbolic environment --------------------------------- *)

type 's env =
  { outs : Signal.t Int.Map.t         (* static output -> value *)
  ; conds : Signal.t Int.Map.t        (* cond_out -> value *)
  ; nxt : Signal.t option             (* next state index as a signal, None = stay *)
  }

let state_width = 8
let stay_marker = 0xff      (* nxt: no `next` ran on this path *)
let inc_marker = 0xfe       (* nxt: `inc` ran *)

let rec eval ~(index : 's -> int) (env : 's env) (stmts : 's stmt list) : 's env =
  match stmts with
  | [] -> env
  | Set (Static k, v) :: rest ->
    if Signal.width v <> 1 then error "output %d assigned a %d-bit value" k (Signal.width v);
    eval ~index { env with outs = Map.set env.outs ~key:k ~data:v } rest
  | Set (Cond k, v) :: rest ->
    if Signal.width v <> 1 then error "cond_out %d assigned a %d-bit value" k (Signal.width v);
    eval ~index { env with conds = Map.set env.conds ~key:k ~data:v } rest
  | Next s :: rest ->
    eval ~index { env with nxt = Some (Signal.of_int ~width:state_width (index s)) } rest
  | Inc :: rest ->
    eval ~index { env with nxt = Some (Signal.of_int ~width:state_width inc_marker) } rest
  | If (c, t, e) :: rest ->
    if Signal.width c <> 1 then error "a condition is %d bits wide" (Signal.width c);
    let et = eval ~index env t and ee = eval ~index env e in
    let merge a b = Map.merge a b ~f:(fun ~key:_ -> function
      | `Both (x, y) -> Some (if Signal.equal x y then x else Signal.mux2 c x y)
      | `Left x -> Some (Signal.mux2 c x Signal.gnd)
      | `Right y -> Some (Signal.mux2 c Signal.gnd y))
    in
    let nxt =
      match et.nxt, ee.nxt with
      | None, None -> None
      | Some x, Some y -> Some (if Signal.equal x y then x else Signal.mux2 c x y)
      | Some x, None -> Some (Signal.mux2 c x (Signal.of_int ~width:state_width (-1 land 0xff)))
      | None, Some y -> Some (Signal.mux2 c (Signal.of_int ~width:state_width (-1 land 0xff)) y)
    in
    eval ~index { outs = merge et.outs ee.outs; conds = merge et.conds ee.conds; nxt } rest

(* ---- evaluation of the expressions over all input assignments -------- *)

(* every input wire a list of signals depends on, as input numbers *)
let inputs_of (signals : Signal.t list) =
  let circuit = Circuit.create_exn ~name:"probe" (List.mapi signals ~f:(fun i s -> Signal.output (sprintf "o%d" i) s)) in
  Circuit.inputs circuit
  |> List.concat_map ~f:(fun s -> Signal.names s)
  |> List.map ~f:Tinyqv.index_of_input_name
  |> List.dedup_and_sort ~compare:Int.compare

(* [table signals] : for every assignment of the used inputs (index bit i =
   input ins.(i)), the integer value of every signal *)
let table (ins : int list) (signals : Signal.t list) : int array array =
  let outs = List.mapi signals ~f:(fun i s -> Signal.output (sprintf "o%d" i) s) in
  (* [ins] was computed from these very signals, so every one is a port *)
  let ins_a = Array.of_list ins in
  let circuit = Circuit.create_exn ~name:"state" outs in
  let sim = Cyclesim.create circuit in
  let in_ports = Array.map ins_a ~f:(fun k -> Cyclesim.in_port sim (Tinyqv.input_name k)) in
  let out_ports = List.mapi signals ~f:(fun i _ -> Cyclesim.out_port sim (sprintf "o%d" i)) |> Array.of_list in
  let n = Array.length ins_a in
  Array.init (1 lsl n) ~f:(fun a ->
    Array.iteri in_ports ~f:(fun i p -> p := Bits.of_int ~width:1 ((a lsr i) land 1));
    Cyclesim.cycle sim;
    Array.map out_ports ~f:(fun p -> Bits.to_int !p))

(* ---- the compiled row ------------------------------------------------ *)

type tree =
  { t_inputs : int list        (* input numbers the LUT depends on, in LUT bit order after mux assignment *)
  ; t_fn : int list -> bool    (* indicator over an assignment of ALL state inputs (index = position in ins) *)
  ; t_jump : int
  ; t_out : int                (* 21-bit output word *)
  }

type row =
  { mux : int array            (* mux -> input number *)
  ; mutable inc : bool
  ; jmp : int array            (* per tree *)
  ; out : int array            (* per tree, then default *)
  ; lut : int array            (* per tree, then per cond *)
  }

let empty_row (cfg : Cfg.t) =
  { mux = Array.create ~len:cfg.mux_count cfg.unused_input
  ; inc = false
  ; jmp = Array.create ~len:(Cfg.n_trees cfg) 0
  ; out = Array.create ~len:(Cfg.n_trees cfg + 1) 0
  ; lut = Array.create ~len:(Cfg.n_trees cfg + Cfg.n_conds cfg) 0
  }

(* the smallest subset of [ins] (as positions) the indicator depends on,
   assignments where [care a] is false being don't-cares; at most [max] *)
let support ~n ~(care : int -> bool) ~(f : int -> bool) ~max =
  let depends_only_on (subset : int list) =
    (* for every pair of assignments equal on the subset and both cared about, f agrees *)
    let key a = List.fold subset ~init:0 ~f:(fun acc i -> (acc lsl 1) lor ((a lsr i) land 1)) in
    let seen = Hashtbl.create (module Int) in
    let ok = ref true in
    for a = 0 to (1 lsl n) - 1 do
      if care a then
        match Hashtbl.find seen (key a) with
        | None -> Hashtbl.set seen ~key:(key a) ~data:(f a)
        | Some v -> if Bool.(v <> f a) then ok := false
    done;
    !ok
  in
  let rec subsets k from = if k = 0 then [ [] ] else
      List.concat_map (List.range from n) ~f:(fun i -> List.map (subsets (k - 1) (i + 1)) ~f:(fun r -> i :: r))
  in
  let rec go k = if k > max then None else
      match List.find (subsets k 0) ~f:depends_only_on with Some s -> Some s | None -> go (k + 1)
  in
  go 0

(* ---- analysing one state ------------------------------------------- *)

type behaviour = { b_next : int; b_out : int; b_set : int list (* assignments *) }

type analysis =
  { a_name : string
  ; a_me : int
  ; a_ins : int list              (* input numbers the state reads *)
  ; a_n : int
  ; a_cond : int -> int -> int    (* cond k, assignment -> bit *)
  ; a_stays : behaviour list      (* vectors that stay, by outputs (most common first) *)
  ; a_moves : behaviour list
  ; a_inc : behaviour option    (* an explicit `inc` leg, its outputs *)      (* vectors that leave, in order of first appearance *)
  }

let analyse_env (cfg : Cfg.t) ~(name : string) ~(me : int) (env : 's env) : analysis =
  let n_out = Cfg.n_outputs cfg in
  let s = () in
  let name () = name in
  Map.iter_keys env.outs ~f:(fun k -> if k >= n_out then error "%s: output %d does not exist (%d outputs)" (name s) k n_out);
  Map.iter_keys env.conds ~f:(fun k -> if k >= Cfg.n_conds cfg then error "%s: cond_out %d does not exist" (name s) k);
  let out_sigs = List.init n_out ~f:(fun k -> Option.value (Map.find env.outs k) ~default:Signal.gnd) in
  let cond_sigs = List.init (Cfg.n_conds cfg) ~f:(fun k -> Option.value (Map.find env.conds k) ~default:Signal.gnd) in
  let nxt_sig = Option.value env.nxt ~default:(Signal.of_int ~width:state_width 0xff) in
  let signals = nxt_sig :: (out_sigs @ cond_sigs) in
  let ins = inputs_of signals in
  let n = List.length ins in
  if n > cfg.mux_count then
    error "%s reads %d inputs (%s); the machine has %d muxes" (name s) n
      (String.concat ~sep:", " (List.map ins ~f:(fun k -> Tinyqv.input_names.(k)))) cfg.mux_count;
  let tbl = table ins signals in
  (* 0xff = no `next` ran on this path (the implicit stay); an explicit
     `next <this state>` is a self-jump and compiles to a tree like any move *)
  let next_of a = let v = tbl.(a).(0) in if v = stay_marker then -1 else if v = inc_marker then -2 else v in
  let out_of a = List.foldi (List.range 0 n_out) ~init:0 ~f:(fun i acc _ -> acc lor (tbl.(a).(1 + i) lsl i)) in
  let behaviours =
    List.fold (List.range 0 (1 lsl n)) ~init:[] ~f:(fun acc a ->
      let nx = next_of a and o = out_of a in
      if List.exists acc ~f:(fun b -> b.b_next = nx && b.b_out = o)
      then List.map acc ~f:(fun b -> if b.b_next = nx && b.b_out = o then { b with b_set = b.b_set @ [ a ] } else b)
      else acc @ [ { b_next = nx; b_out = o; b_set = [ a ] } ])
  in
  let stays, rest = List.partition_tf behaviours ~f:(fun b -> b.b_next = -1) in
  let incs, moves = List.partition_tf rest ~f:(fun b -> b.b_next = -2) in
  let stays = List.stable_sort stays ~compare:(fun a b -> compare (List.length b.b_set) (List.length a.b_set))
              |> List.map ~f:(fun b -> { b with b_next = me }) in
  let a_inc = match incs with
    | [] -> None
    | [ b ] -> if List.is_empty stays then Some { b with b_next = me + 1 }
      else error "%s: `inc` on some paths and no `next` on others: with inc the state must leave (or inc) on every input" (name s)
    | _ -> error "%s: `inc` with two different output sets; the inc path has one output word" (name s) in
  { a_name = name s; a_me = me; a_ins = ins; a_n = n; a_cond = (fun k a -> tbl.(a).(1 + n_out + k)); a_stays = stays; a_moves = moves; a_inc }

let analyse (cfg : Cfg.t) ~(index : 's -> int) ~(name : 's -> string) (ch : 's chroma) (s : 's) : analysis =
  let env0 = { outs = Int.Map.empty; conds = Int.Map.empty; nxt = None } in
  let env = eval ~index env0 (ch.globals @ ch.body s) in
  analyse_env cfg ~name:(name s) ~me:(index s) env

(* ---- laying a state out ---------------------------------------------- *)

(* What happens when no tree matches depends on how the state was reached:
   normally the machine stays, but after an inc chain (loop_valid set, the
   chain's first state in loop_si) it returns to that first state.  The
   chroma has plain FSM semantics, so the compiler may use inc for a leg to
   the next state only when the hardware's behaviour is the one the author
   wrote: the chain's end either matches on every input vector, or its
   "else" is a move back to the chain's start (then that move IS the loop
   return and costs nothing), and no state inside the chain is entered by
   a jump from elsewhere (a jump clears loop_valid). *)

type nomatch =
  | Stay of int                 (* default outputs; the state stays *)
  | Inc of int                  (* default outputs; fall into the next state *)
  | Return of int               (* default outputs; back to loop_si (the chain start) *)
  | Never                       (* every vector matches a tree *)

type layout =
  { l_nomatch : nomatch
  ; l_trees : behaviour list    (* tree 0 first *)
  ; l_specs : ((int -> bool) * (int -> bool)) list   (* per tree: care, indicator *)
  ; l_supports : int list list  (* per tree: input numbers *)
  }

let rec permutations = function
  | [] -> [ [] ]
  | l -> List.concat_map l ~f:(fun x -> List.map (permutations (List.filter l ~f:(fun y -> not (phys_equal x y)))) ~f:(fun r -> x :: r))

(* the trees' LUT supports for a given tree order, if they all fit *)
let supports_of (cfg : Cfg.t) (a : analysis) trees =
  let specs =
    List.folding_map trees ~init:(fun _ -> true) ~f:(fun care b ->
      let in_set x = List.mem b.b_set x ~equal:Int.equal in
      ((fun x -> care x && not (in_set x)), (care, in_set)))
  in
  let sups = List.mapi specs ~f:(fun t (care, f) ->
    let max = (List.nth_exn cfg.trees t).lut_size in
    Option.map (support ~n:a.a_n ~care ~f ~max) ~f:(List.map ~f:(List.nth_exn a.a_ins))) in
  if List.for_all sups ~f:Option.is_some then Some (specs, List.map sups ~f:(fun x -> Option.value_exn x)) else None

(* how a state is entered: by jumps only (loop_valid clear: a no-match
   stays), only at the end of an inc chain from [start] (a no-match returns
   there), or either way (then the row must match on every vector, and may
   not inc: which chain start the hardware remembers would depend on the
   path) *)
type ctx =
  | Clean               (* by jumps only: loop_valid clear in the hardware and in the chroma's model *)
  | Chain of int        (* at the end of an inc chain the COMPILER made from [start]: the hardware
                           remembers it, the chroma's model does not *)
  | Mixed               (* either way *)
  | Explicit            (* after an explicit `inc`: both remember the same chain start *)

let ctx_to_string = function Clean -> "-" | Chain c -> Int.to_string c | Mixed -> "mixed" | Explicit -> "inc"

(* the candidate layouts of a state, best first; [has_next] says whether a
   state follows (inc needs one; the successor's agreement is the caller's
   business) *)
let layouts (cfg : Cfg.t) (a : analysis) ~(ctx : ctx) ~(has_next : bool) : layout list =
  let n_trees = Cfg.n_trees cfg in
  let me = a.a_me in
  (* the self-jump stays other than the default one become trees *)
  let default_stay, self_trees = match a.a_stays with [] -> None, [] | d :: rest -> Some d, rest in
  let moves = a.a_moves @ self_trees in
  let without b = List.filter moves ~f:(fun x -> not (phys_equal x b)) in
  (* (what a no-match does, the behaviour it stands for, the trees) *)
  let nomatch_options : (nomatch * behaviour option * behaviour list) list =
    match a.a_inc, ctx, default_stay with
    | Some b, (Clean | Explicit), _ ->
      (* an explicit inc: the no-match IS the inc, whatever the context; the
         model and the hardware both set loop_si here (or keep it) *)
      [ (Inc b.b_out, Some b, moves) ]
    | Some _, (Chain _ | Mixed), _ ->
      (* a compiler-made inc into a state with its own inc: the hardware
         would keep the compiler's chain start, the model would set its own *)
      []
    | None, Explicit, Some d -> [ (Stay d.b_out, Some d, moves) ]
    | None, Explicit, None -> [ (Never, None, moves) ]
    | None, Clean, Some d -> [ (Stay d.b_out, Some d, moves) ]
    | None, Chain _, Some d ->
      (* at the end of an inc chain a no-match returns to the start: the
         implicit stay must be a real (self-jump) tree, if one is free *)
      [ (Never, None, moves @ [ d ]) ]
    | None, Mixed, Some d -> [ (Never, None, moves @ [ d ]) ]
    | None, Mixed, None -> [ (Never, None, moves) ]
    | None, Clean, None ->
      (* trees first: inc couples the state to its successor; it is the
         fallback when the legs outnumber the trees *)
      let incs = List.filter_map moves ~f:(fun b ->
        if b.b_next = me + 1 && List.length moves > 1 && has_next then Some (Inc b.b_out, Some b, without b) else None) in
      (Never, None, moves) :: incs
    | None, Chain start, None ->
      let rets = List.filter_map moves ~f:(fun b ->
        if b.b_next = start then Some (Return b.b_out, Some b, without b) else None) in
      let incs = List.filter_map moves ~f:(fun b ->
        if b.b_next = me + 1 && has_next then Some (Inc b.b_out, Some b, without b) else None) in
      rets @ [ (Never, None, moves) ] @ incs
  in
  (* a tree may also stand for the no-match behaviour, taking the part of it
     that some few inputs decide (the largest function of those inputs inside
     it), so that the remaining behaviours get simpler on what is left: the
     yosys-prism dialect's "if (a || !b || !c) ... else if (d) ... else" with
     the first and last legs alike compiles that way *)
  let pre_trees (b : behaviour) : behaviour list =
    let n = a.a_n in
    let in_b x = List.mem b.b_set x ~equal:Int.equal in
    let max = (List.hd_exn cfg.trees).lut_size in
    let rec subsets k from = if k = 0 then [ [] ] else
        List.concat_map (List.range from n) ~f:(fun i -> List.map (subsets (k - 1) (i + 1)) ~f:(fun r -> i :: r)) in
    List.concat_map (List.range 1 (Int.min max n + 1)) ~f:(fun k -> subsets k 0)
    |> List.filter_map ~f:(fun j ->
      let key x = List.fold j ~init:0 ~f:(fun acc i -> (acc lsl 1) lor ((x lsr i) land 1)) in
      (* the keys every one of whose vectors is in b *)
      let bad = Hashtbl.create (module Int) in
      List.iter (List.range 0 (1 lsl n)) ~f:(fun x -> if not (in_b x) then Hashtbl.set bad ~key:(key x) ~data:());
      let s0 = List.filter (List.range 0 (1 lsl n)) ~f:(fun x -> not (Hashtbl.mem bad (key x))) in
      if List.is_empty s0 || List.length s0 = List.length b.b_set then None else Some { b with b_set = s0 })
  in
  let options =
    List.concat_map nomatch_options ~f:(fun (nm, nb, trees) ->
      (nm, trees) :: (match nb with
        | Some b when List.length trees < n_trees -> List.map (pre_trees b) ~f:(fun pre -> (nm, pre :: trees))
        | _ -> []))
  in
  List.concat_map options ~f:(fun (nm, trees) ->
    if List.length trees > n_trees then []
    else
      List.filter_map (permutations trees) ~f:(fun order ->
        Option.map (supports_of cfg a order) ~f:(fun (specs, sups) ->
          { l_nomatch = nm; l_trees = order; l_specs = specs; l_supports = sups })))

let row_of (cfg : Cfg.t) (a : analysis) (l : layout) : row option =
  let n_trees = Cfg.n_trees cfg in
  let row = empty_row cfg in
  (match l.l_nomatch with
   | Stay o | Return o -> row.out.(n_trees) <- o
   | Inc o -> row.inc <- true; row.out.(n_trees) <- o
   | Never -> ());
  let cond_supports =
    List.init (Cfg.n_conds cfg) ~f:(fun k ->
      let max = (List.nth_exn cfg.conds k).lut_size in
      match support ~n:a.a_n ~care:(fun _ -> true) ~f:(fun x -> a.a_cond k x = 1) ~max with
      | Some sup -> List.map sup ~f:(List.nth_exn a.a_ins)
      | None -> error "%s: cond_out[%d] depends on more than %d inputs" a.a_name k max)
  in
  let tree_supports_all = List.mapi cfg.trees ~f:(fun t _ -> Option.value (List.nth l.l_supports t) ~default:[]) in
  let comps =
    List.map2_exn cfg.trees tree_supports_all ~f:(fun c sup -> (Cfg.muxes_of cfg c, sup))
    @ List.map2_exn cfg.conds cond_supports ~f:(fun c sup -> (Cfg.muxes_of cfg c, sup))
  in
  (* one variable per (component, input): a mux of that component; a mux may
     serve several components only with the same input on it *)
  let vars = List.concat_map comps ~f:(fun (muxes, sup) -> List.map sup ~f:(fun k -> (muxes, k))) in
  let rec assign (asg : (int * int) list) = function
    | [] -> Some asg
    | (muxes, k) :: rest ->
      if List.exists asg ~f:(fun (m, k') -> k' = k && List.mem muxes m ~equal:Int.equal) then assign asg rest
      else List.find_map muxes ~f:(fun m -> if List.exists asg ~f:(fun (m', _) -> m' = m) then None else assign ((m, k) :: asg) rest)
  in
  match assign [] vars with
  | None -> None
  | Some asg ->
    List.iter asg ~f:(fun (m, k) -> row.mux.(m) <- k);
    let pos_of_input k = fst (List.findi_exn a.a_ins ~f:(fun _ x -> x = k)) in
    let lut_of (c : Cfg.component) ~(care : int -> bool) (f : int -> bool) =
      let muxes = Cfg.muxes_of cfg c in
      let wired = List.filter_mapi muxes ~f:(fun i m ->
        let k = row.mux.(m) in
        if List.mem a.a_ins k ~equal:Int.equal then Some (i, pos_of_input k) else None) in
      let bits = ref 0 in
      for j = 0 to (1 lsl c.lut_size) - 1 do
        let consistent x = List.for_all wired ~f:(fun (i, pos) -> (j lsr i) land 1 = (x lsr pos) land 1) in
        let cands = List.filter (List.range 0 (1 lsl a.a_n)) ~f:consistent in
        let v = match List.find cands ~f:care with
          | Some x -> f x
          | None -> (match cands with x :: _ -> f x | [] -> false) in
        if v then bits := !bits lor (1 lsl j)
      done;
      !bits
    in
    List.iteri l.l_trees ~f:(fun t b ->
      let care, in_set = List.nth_exn l.l_specs t in
      row.lut.(t) <- lut_of (List.nth_exn cfg.trees t) ~care in_set;
      row.jmp.(t) <- b.b_next;
      row.out.(t) <- b.b_out);
    List.iteri cond_supports ~f:(fun k _ ->
      row.lut.(n_trees + k) <- lut_of (List.nth_exn cfg.conds k) ~care:(fun _ -> true) (fun x -> a.a_cond k x = 1));
    Some row

(* ---- all states: inc chains need the successor's agreement ----------- *)

let compile_states (cfg : Cfg.t) (analyses : analysis array) : row array =
  let n = Array.length analyses in
  (* every state some tree of another state jumps to *)
  let jump_targets =
    Array.to_list analyses
    |> List.concat_map ~f:(fun a -> List.filter_map a.a_moves ~f:(fun b -> if b.b_next = a.a_me + 1 then None else Some b.b_next))
    |> Int.Set.of_list in
  (* how the successor of [s] is entered after layout [l] *)
  let successor_ctx s ctx (l : layout) : ctx =
    match l.l_nomatch with
    | Inc _ when Option.is_some analyses.(s).a_inc -> Explicit
    | Inc _ ->
      let start = match ctx with Chain c -> c | _ -> s in
      let tree_jump = List.exists l.l_trees ~f:(fun b -> b.b_next = s + 1) in
      if Set.mem jump_targets (s + 1) || tree_jump then Mixed else Chain start
    | _ -> Clean
  in
  (* memo: (state, ctx) -> the first layout whose successors can follow *)
  let memo = Hashtbl.create (module String) in
  let key s ctx = sprintf "%d/%s" s (ctx_to_string ctx) in
  let rec choose s (ctx : ctx) : (layout * row) option =
    Hashtbl.find_or_add memo (key s ctx) ~default:(fun () ->
      if s >= n then None
      else begin
        let a = analyses.(s) in
        List.find_map (layouts cfg a ~ctx ~has_next:(s + 1 < n)) ~f:(fun l ->
          match row_of cfg a l with
          | None -> None
          | Some r ->
            if s + 1 >= n || Option.is_some (choose (s + 1) (successor_ctx s ctx l)) then Some (l, r) else None)
      end)
  in
  let rows = Array.create ~len:n (empty_row cfg) in
  let ctx = ref Clean in
  for s = 0 to n - 1 do
    (match choose s !ctx with
     | Some (l, r) ->
       if Option.is_some (Sys.getenv "PRISM_DEBUG") then
         eprintf "layout %s ctx=%s: %s, trees %s, stays %d\n" analyses.(s).a_name (ctx_to_string !ctx)
           (match l.l_nomatch with Stay _ -> "stay" | Inc _ -> "inc" | Return _ -> "return" | Never -> "never")
           (String.concat ~sep:" " (List.map l.l_trees ~f:(fun b -> sprintf "->%d/%06x" b.b_next b.b_out)))
           (List.length analyses.(s).a_stays);
       rows.(s) <- r;
       ctx := successor_ctx s !ctx l
     | None ->
       let n_trees = Cfg.n_trees cfg in
       (* the first state that has no layout at all, following the chain
          contexts greedily from here *)
       let rec find t ctx_t =
         if t >= n then (s, !ctx)
         else begin
           let a = analyses.(t) in
           match List.find_map (layouts cfg a ~ctx:ctx_t ~has_next:(t + 1 < n)) ~f:(fun l -> Option.map (row_of cfg a l) ~f:(fun _ -> l)) with
           | None -> (t, ctx_t)
           | Some l -> find (t + 1) (successor_ctx t ctx_t l)
         end
       in
       let t, ctx_t = find s !ctx in
       let a = analyses.(t) in
       if Option.is_some (Sys.getenv "PRISM_DEBUG") then begin
         eprintf "cannot lay out %s (ctx %s), inputs %s\n" a.a_name (ctx_to_string ctx_t)
           (String.concat ~sep:"," (List.map a.a_ins ~f:(fun k -> Tinyqv.input_names.(k))));
         List.iter a.a_moves ~f:(fun b -> eprintf "  move ->%d out %06x on %d of %d vectors\n" b.b_next b.b_out (List.length b.b_set) (1 lsl a.a_n));
         List.iter a.a_stays ~f:(fun b -> eprintf "  stay out %06x on %d vectors\n" b.b_out (List.length b.b_set))
       end;
       let legs = List.length a.a_moves + Int.max 0 (List.length a.a_stays - 1) + (if Option.is_some a.a_inc then 1 else 0) in
       let moves_s = String.concat ~sep:", " (List.map a.a_moves ~f:(fun b -> sprintf "-> %d" b.b_next)) in
       (match ctx_t with
        | Explicit ->
          error "%s follows an explicit inc and cannot be laid out: its %d legs (%s) need %d trees" a.a_name legs moves_s n_trees
        | Chain c ->
          error "%s continues an inc chain from state %d and cannot be laid out: when nothing matches the hardware returns to %d (make that an explicit `next` leg, or let the state match on every input); its %d legs (%s) need %d trees" a.a_name c c legs moves_s n_trees
        | Mixed ->
          error "%s is entered both by inc and by jumps and cannot be laid out so that it matches on every input (its %d legs: %s); spell its else out or avoid the inc" a.a_name legs moves_s
        | Clean ->
          if legs > n_trees then
            error "%s has %d transition legs (%s) but the machine has %d decision trees; split the state (an else to the next declared state is free when that state matches on every input or returns here)"
              a.a_name legs moves_s n_trees
          else
            error "%s: a transition condition depends on more inputs than its LUT has, or the inputs (%s) do not fit the muxes; split the state or the condition"
              a.a_name (String.concat ~sep:", " (List.map a.a_ins ~f:(fun k -> Tinyqv.input_names.(k))))))
  done;
  rows

(* the rows the source does not define: the `default:` arm *)
let default_row (cfg : Cfg.t) ~(index : 's -> int) (ch : 's chroma) : row =
  let env0 = { outs = Int.Map.empty; conds = Int.Map.empty; nxt = None } in
  let env = eval ~index env0 (ch.globals @ [ Next ch.default_next ]) in
  (* a state of its own (number cfg.states: none of the real ones), laid
     out like any other: an always-true tree to default_next, the globals'
     outputs through the muxes and LUTs when they read inputs *)
  let a = analyse_env cfg ~name:"default" ~me:cfg.states env in
  match List.find_map (layouts cfg a ~ctx:Clean ~has_next:false) ~f:(row_of cfg a) with
  | Some r -> r
  | None ->
    error "the default outputs (before the case) cannot be laid out: they read %s"
      (String.concat ~sep:", " (List.map a.a_ins ~f:(fun k -> Tinyqv.input_names.(k))))

(* ---- the whole table ------------------------------------------------- *)

type 's compiled =
  { chroma : 's chroma
  ; cfg : Cfg.t
  ; rows : row array                 (* cfg.states rows *)
  ; state_names : string array       (* the defined ones *)
  }

let compile (type s) (cfg : Cfg.t) (ch : s chroma) : s compiled =
  let module S = (val ch.states : State with type t = s) in
  let all = S.all in
  let index s = fst (List.findi_exn all ~f:(fun _ x -> S.compare x s = 0)) in
  let name s = Sexp.to_string (S.sexp_of_t s) in
  if List.length all > cfg.states then error "%d states but the machine has %d" (List.length all) cfg.states;
  let analyses = Array.of_list (List.map all ~f:(analyse cfg ~index ~name ch)) in
  let defined = compile_states cfg analyses in
  let dflt = default_row cfg ~index ch in
  let rows = Array.init cfg.states ~f:(fun i -> if i < Array.length defined then defined.(i) else dflt) in
  { chroma = ch; cfg; rows; state_names = Array.of_list (List.map all ~f:name) }

(* ---- words ----------------------------------------------------------- *)

(* the STEW as a list of bits, LSB first *)
let word (cfg : Cfg.t) (row : row) : bool array =
  let w = Array.create ~len:cfg.stew_size false in
  let place positions value =
    List.iteri positions ~f:(fun i p -> w.(p) <- (value lsr i) land 1 = 1) in
  place cfg.inc_pos (if row.inc then 1 else 0);
  let muxv = Array.foldi row.mux ~init:0 ~f:(fun m acc k -> acc lor (k lsl (m * cfg.mux_size))) in
  place cfg.mux_pos muxv;
  List.iteri cfg.jmp_pos ~f:(fun t p -> place p row.jmp.(t));
  List.iteri cfg.out_pos ~f:(fun t p -> place p row.out.(t));
  List.iteri cfg.lut_pos ~f:(fun t p -> place p row.lut.(t));
  w

let hex_of_word (w : bool array) =
  let n = Array.length w in
  String.init (n / 4) ~f:(fun i ->
    let nib = n - 4 * (i + 1) in
    let v = List.fold (List.range 0 4) ~init:0 ~f:(fun acc b -> acc lor ((if w.(nib + b) then 1 else 0) lsl b)) in
    "0123456789abcdef".[v])

let words32_of_word (w : bool array) =
  (* most significant 32-bit word first *)
  let n = Array.length w in
  List.init (n / 32) ~f:(fun i ->
    let lo = n - 32 * (i + 1) in
    List.fold (List.range 0 32) ~init:0 ~f:(fun acc b -> acc lor ((if w.(lo + b) then 1 else 0) lsl b)))

(* the inverse of [word]: a row from its STEW bits *)
let row_of_word (cfg : Cfg.t) (w : bool array) : row =
  let get positions = List.foldi positions ~init:0 ~f:(fun i acc p -> if w.(p) then acc lor (1 lsl i) else acc) in
  let row = empty_row cfg in
  row.inc <- get cfg.inc_pos = 1;
  let muxv = get cfg.mux_pos in
  Array.iteri row.mux ~f:(fun m _ -> row.mux.(m) <- (muxv lsr (m * cfg.mux_size)) land ((1 lsl cfg.mux_size) - 1));
  List.iteri cfg.jmp_pos ~f:(fun t p -> row.jmp.(t) <- get p);
  List.iteri cfg.out_pos ~f:(fun t p -> row.out.(t) <- get p);
  List.iteri cfg.lut_pos ~f:(fun t p -> row.lut.(t) <- get p);
  row
