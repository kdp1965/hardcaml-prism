(* The Verilog front end: the chroma dialect yosys-prism compiles (a module
   with localparams, `assign` / `wire` aliases of in_data and out_data, and
   one `always @*` block whose case statement is the machine) parsed into
   the same chroma description the OCaml DSL builds, so the compiler, the
   lockstep check and the outputs are shared.

   This is a parser for that subset, not a Verilog implementation: what it
   does not understand is an error naming the line, never a guess.  The
   state numbering is the case order (as yosys-prism's is); a localparam
   that disagrees with it is reported. *)

open Core
open Hardcaml
open Dsl

exception Parse_error of string

let fail fmt = Printf.ksprintf (fun s -> raise (Parse_error s)) fmt

(* ---- tokens ---------------------------------------------------------- *)

type token =
  | Id of string
  | Num of int * int option      (* value, declared width *)
  | Sym of string
  | Eof

type tok = { t : token; line : int }

let tokenize (text : string) : tok array =
  let n = String.length text in
  let toks = ref [] in
  let line = ref 1 in
  let i = ref 0 in
  let push t = toks := { t; line = !line } :: !toks in
  let peek k = if !i + k < n then text.[!i + k] else '\000' in
  let two = [ "&&"; "||"; "=="; "!="; "<="; ">="; "<<"; ">>"; "@*" ] in
  while !i < n do
    let c = text.[!i] in
    if Char.equal c '\n' then (incr line; incr i)
    else if Char.is_whitespace c then incr i
    else if Char.equal c '/' && Char.equal (peek 1) '/' then begin
      while !i < n && not (Char.equal text.[!i] '\n') do incr i done
    end
    else if Char.equal c '/' && Char.equal (peek 1) '*' then begin
      i := !i + 2;
      while !i + 1 < n && not (Char.equal text.[!i] '*' && Char.equal text.[!i + 1] '/') do
        if Char.equal text.[!i] '\n' then incr line;
        incr i
      done;
      i := !i + 2
    end
    else if Char.equal c '`' then begin
      while !i < n && not (Char.equal text.[!i] '\n') do incr i done
    end
    else if Char.is_alpha c || Char.equal c '_' || Char.equal c '$' then begin
      let j = ref !i in
      while !j < n && (Char.is_alphanum text.[!j] || Char.equal text.[!j] '_' || Char.equal text.[!j] '$') do incr j done;
      push (Id (String.sub text ~pos:!i ~len:(!j - !i)));
      i := !j
    end
    else if Char.equal c '\'' && (Char.is_alpha (peek 1)) then begin
      (* an unsized based literal: 'h0, 'b1 *)
      let base = Char.lowercase (peek 1) in
      let k = ref (!i + 2) in
      while !k < n && (Char.is_alphanum text.[!k] || Char.equal text.[!k] '_') do incr k done;
      let digits = String.sub text ~pos:(!i + 2) ~len:(!k - !i - 2) in
      let v = match base with
        | 'b' -> Int.of_string ("0b" ^ digits) | 'h' -> Int.of_string ("0x" ^ digits)
        | 'd' -> Int.of_string digits | 'o' -> Int.of_string ("0o" ^ digits)
        | _ -> fail "line %d: unknown number base '%c" !line base in
      push (Num (v, None));
      i := !k
    end
    else if Char.is_digit c then begin
      (* decimal, or <size>'<base><digits> *)
      let j = ref !i in
      while !j < n && (Char.is_digit text.[!j] || Char.equal text.[!j] '_') do incr j done;
      let lead = String.filter (String.sub text ~pos:!i ~len:(!j - !i)) ~f:(fun ch -> not (Char.equal ch '_')) in
      if !j < n && Char.equal text.[!j] '\'' then begin
        let base = Char.lowercase text.[!j + 1] in
        let k = ref (!j + 2) in
        while !k < n && (Char.is_alphanum text.[!k] || Char.equal text.[!k] '_') do incr k done;
        let digits = String.filter (String.sub text ~pos:(!j + 2) ~len:(!k - !j - 2)) ~f:(fun ch -> not (Char.equal ch '_'))
                     |> String.map ~f:(fun ch -> match ch with 'x' | 'X' | 'z' | 'Z' | '?' -> '0' | ch -> ch) in
        let v =
          match base with
          | 'b' -> Int.of_string ("0b" ^ digits)
          | 'h' -> Int.of_string ("0x" ^ digits)
          | 'd' -> Int.of_string digits
          | 'o' -> Int.of_string ("0o" ^ digits)
          | _ -> fail "line %d: unknown number base '%c" !line base
        in
        push (Num (v, Some (Int.of_string lead)));
        i := !k
      end else begin
        push (Num (Int.of_string lead, None));
        i := !j
      end
    end
    else begin
      let s2 = if !i + 1 < n then String.sub text ~pos:!i ~len:2 else "" in
      if List.mem two s2 ~equal:String.equal then (push (Sym s2); i := !i + 2)
      else (push (Sym (String.of_char c)); incr i)
    end
  done;
  push Eof;
  Array.of_list (List.rev !toks)

(* ---- AST -------------------------------------------------------------- *)

type expr =
  | E_num of int * int option
  | E_id of string
  | E_index of string * expr                  (* name[i] *)
  | E_slice of string * expr * expr           (* name[a:b] *)
  | E_unop of string * expr
  | E_binop of string * expr * expr
  | E_cond of expr * expr * expr
  | E_concat of expr list
  | E_repl of expr * expr                      (* {n{e}} *)

type lhs = L_name of string | L_index of string * expr | L_slice of string * expr * expr

type stmt =
  | S_block of stmt list
  | S_if of expr * stmt * stmt option
  | S_case of expr * (expr list option * stmt) list     (* None = default *)
  | S_assign of lhs * expr
  | S_nb_assign of lhs * expr                           (* <= : only in the skipped register block *)
  | S_empty

(* ---- parser ----------------------------------------------------------- *)

type parser = { toks : tok array; mutable pos : int }

let peek p = p.toks.(p.pos).t
let peek_tok p = p.toks.(p.pos)
let advance p = p.pos <- p.pos + 1
let line p = p.toks.(p.pos).line

let expect_sym p s =
  match peek p with
  | Sym s' when String.equal s s' -> advance p
  | _ -> fail "line %d: expected '%s'" (line p) s

let expect_id p =
  match peek p with
  | Id s -> advance p; s
  | _ -> fail "line %d: expected an identifier" (line p)

let accept_sym p s = match peek p with Sym s' when String.equal s s' -> advance p; true | _ -> false
let accept_id p s = match peek p with Id s' when String.equal s s' -> advance p; true | _ -> false

let rec parse_expr p = parse_cond p

and parse_cond p =
  let c = parse_or p in
  if accept_sym p "?" then begin
    let a = parse_expr p in
    expect_sym p ":";
    let b = parse_expr p in
    E_cond (c, a, b)
  end else c

and parse_binary p ops next =
  let rec loop lhs =
    match peek p with
    | Sym s when List.mem ops s ~equal:String.equal -> advance p; loop (E_binop (s, lhs, next p))
    | _ -> lhs
  in
  loop (next p)

and parse_or p = parse_binary p [ "||" ] parse_and
and parse_and p = parse_binary p [ "&&" ] parse_bor
and parse_bor p = parse_binary p [ "|" ] parse_xor
and parse_xor p = parse_binary p [ "^" ] parse_band
and parse_band p = parse_binary p [ "&" ] parse_eq
and parse_eq p = parse_binary p [ "=="; "!=" ] parse_shift
and parse_shift p = parse_binary p [ "<<"; ">>" ] parse_unary

and parse_unary p =
  match peek p with
  | Sym ("!" | "~" | "-" as s) -> advance p; E_unop (s, parse_unary p)
  | _ -> parse_primary p

and parse_primary p =
  match peek p with
  | Num (v, w) -> advance p; E_num (v, w)
  | Sym "(" ->
    advance p;
    let e = parse_expr p in
    expect_sym p ")";
    e
  | Sym "{" ->
    advance p;
    let first = parse_expr p in
    if accept_sym p "{" then begin
      (* replication {N{e}} *)
      let e = parse_expr p in
      expect_sym p "}";
      expect_sym p "}";
      E_repl (first, e)
    end else begin
      let rec items acc =
        if accept_sym p "," then items (parse_expr p :: acc) else (expect_sym p "}"; List.rev acc)
      in
      E_concat (items [ first ])
    end
  | Id name ->
    advance p;
    if accept_sym p "[" then begin
      let a = parse_expr p in
      if accept_sym p ":" then begin
        let b = parse_expr p in
        expect_sym p "]";
        E_slice (name, a, b)
      end else (expect_sym p "]"; E_index (name, a))
    end else E_id name
  | _ -> fail "line %d: unexpected token in expression" (line p)

let parse_lhs p =
  let name = expect_id p in
  if accept_sym p "[" then begin
    let a = parse_expr p in
    if accept_sym p ":" then begin
      let b = parse_expr p in
      expect_sym p "]";
      L_slice (name, a, b)
    end else (expect_sym p "]"; L_index (name, a))
  end else L_name name

let rec parse_stmt p : stmt =
  match peek p with
  | Sym ";" -> advance p; S_empty
  | Id "begin" ->
    advance p;
    let rec items acc =
      match peek p with
      | Id "end" -> advance p; S_block (List.rev acc)
      | Eof -> fail "unterminated begin"
      | _ -> items (parse_stmt p :: acc)
    in
    items []
  | Id "if" ->
    advance p;
    expect_sym p "(";
    let c = parse_expr p in
    expect_sym p ")";
    let t = parse_stmt p in
    let e = if accept_id p "else" then Some (parse_stmt p) else None in
    S_if (c, t, e)
  | Id "case" ->
    advance p;
    expect_sym p "(";
    let sel = parse_expr p in
    expect_sym p ")";
    let rec items acc =
      match peek p with
      | Id "endcase" -> advance p; S_case (sel, List.rev acc)
      | Id "default" ->
        advance p;
        expect_sym p ":";
        items ((None, parse_stmt p) :: acc)
      | Eof -> fail "unterminated case"
      | _ ->
        let rec labels lacc =
          let e = parse_expr p in
          if accept_sym p "," then labels (e :: lacc) else (expect_sym p ":"; List.rev (e :: lacc))
        in
        let ls = labels [] in
        items ((Some ls, parse_stmt p) :: acc)
    in
    items []
  | Id _ ->
    let l = parse_lhs p in
    (match peek p with
     | Sym "=" -> advance p; let e = parse_expr p in expect_sym p ";"; S_assign (l, e)
     | Sym "<=" -> advance p; let e = parse_expr p in expect_sym p ";"; S_nb_assign (l, e)
     | _ -> fail "line %d: expected '=' in a statement" (line p))
  | _ -> fail "line %d: unexpected token at a statement" (line p)

(* out_alias codes a cond_out bit k as cond_code + k *)
let cond_code = 1000

(* the module items we keep *)
type param = { p_value : int; p_width : int }

type modul =
  { m_name : string
  ; params : (string, param) Hashtbl.t
  ; param_order : string list
  ; in_alias : (string, int array) Hashtbl.t      (* name -> in_data bit per element *)
  ; out_alias : (string, int array) Hashtbl.t     (* reg name -> out_data bit per element (-1 = none) *)
  ; wires : (string, int) Hashtbl.t               (* declared widths of wires and regs *)
  ; mutable comb : stmt option
  }

let skip_to_semicolon p =
  let rec go () = match peek p with Sym ";" -> advance p | Eof -> () | _ -> advance p; go () in
  go ()

(* evaluate a constant expression to (value, width) *)
let rec const_eval (m : modul) (e : expr) : int * int =
  match e with
  | E_num (v, Some w) -> (v land ((1 lsl w) - 1), w)
  | E_num (v, None) -> (v, 32)
  | E_id name ->
    (match Hashtbl.find m.params name with
     | Some pm -> (pm.p_value, pm.p_width)
     | None -> fail "%s is not a localparam (in a constant expression)" name)
  | E_index (name, i) ->
    let v, _ = const_eval m (E_id name) and i, _ = const_eval m i in
    ((v lsr i) land 1, 1)
  | E_slice (name, a, b) ->
    let v, _ = const_eval m (E_id name) and a, _ = const_eval m a and b, _ = const_eval m b in
    ((v lsr b) land ((1 lsl (a - b + 1)) - 1), a - b + 1)
  | E_unop ("~", x) -> let v, w = const_eval m x in ((lnot v) land ((1 lsl w) - 1), w)
  | E_unop ("!", x) -> let v, _ = const_eval m x in ((if v = 0 then 1 else 0), 1)
  | E_unop ("-", x) -> let v, w = const_eval m x in ((-v) land ((1 lsl w) - 1), w)
  | E_unop (op, _) -> fail "constant: unknown unary %s" op
  | E_binop (op, a, b) ->
    let va, wa = const_eval m a and vb, wb = const_eval m b in
    let w = Int.max wa wb in
    (match op with
     | "|" -> (va lor vb, w) | "&" -> (va land vb, w) | "^" -> (va lxor vb, w)
     | "<<" -> ((va lsl vb) land ((1 lsl w) - 1), w) | ">>" -> (va lsr vb, w)
     | "&&" -> ((if va <> 0 && vb <> 0 then 1 else 0), 1) | "||" -> ((if va <> 0 || vb <> 0 then 1 else 0), 1)
     | "==" -> ((if va = vb then 1 else 0), 1) | "!=" -> ((if va <> vb then 1 else 0), 1)
     | _ -> fail "constant: unknown operator %s" op)
  | E_cond (c, a, b) -> let vc, _ = const_eval m c in if vc <> 0 then const_eval m a else const_eval m b
  | E_concat es ->
    List.fold es ~init:(0, 0) ~f:(fun (acc, w) e -> let v, ew = const_eval m e in ((acc lsl ew) lor v, w + ew))
  | E_repl (n, e) ->
    let n, _ = const_eval m n in
    let v, w = const_eval m e in
    (List.fold (List.init n ~f:Fn.id) ~init:0 ~f:(fun acc _ -> (acc lsl w) lor v), n * w)

let parse_range p : int option =
  (* [a:b] -> width *)
  if accept_sym p "[" then begin
    let a = parse_expr p in
    expect_sym p ":";
    let b = parse_expr p in
    expect_sym p "]";
    match a, b with
    | E_num (a, _), E_num (b, _) -> Some (a - b + 1)
    | _ -> fail "line %d: a range needs literal bounds" (line p)
  end else None

let parse_module (text : string) : modul =
  let p = { toks = tokenize text; pos = 0 } in
  (* module NAME ( ports ) ; *)
  let rec to_module () = match peek p with Id "module" -> advance p | Eof -> fail "no module" | _ -> advance p; to_module () in
  to_module ();
  let name = expect_id p in
  skip_to_semicolon p;
  let m = { m_name = name; params = Hashtbl.create (module String); param_order = []; in_alias = Hashtbl.create (module String)
          ; out_alias = Hashtbl.create (module String); wires = Hashtbl.create (module String); comb = None } in
  let order = ref [] in
  let add_param name value width =
    Hashtbl.set m.params ~key:name ~data:{ p_value = value; p_width = width };
    order := name :: !order
  in
  (* an alias RHS: in_data[k] / in_data[a:b] / name / name[k] / name[a:b] -> the in_data bits *)
  let rec in_bits (e : expr) : int array =
    match e with
    | E_index ("in_data", i) -> let i, _ = const_eval m i in [| i |]
    | E_slice ("in_data", a, b) -> let a, _ = const_eval m a and b, _ = const_eval m b in Array.init (a - b + 1) ~f:(fun j -> b + j)
    | E_id n -> (match Hashtbl.find m.in_alias n with Some bits -> bits | None -> fail "%s is not an input alias" n)
    | E_index (n, i) -> let bits = in_bits (E_id n) and i, _ = const_eval m i in [| bits.(i) |]
    | E_slice (n, a, b) -> let bits = in_bits (E_id n) and a, _ = const_eval m a and b, _ = const_eval m b in Array.init (a - b + 1) ~f:(fun j -> bits.(b + j))
    | _ -> fail "an alias must be in_data[...] or another alias"
  in
  let rec items () =
    match peek p with
    | Eof -> fail "no endmodule"
    | Id "endmodule" -> ()
    | Id "localparam" ->
      advance p;
      let width = if accept_id p "integer" then Some 32 else parse_range p in
      let rec decls () =
        let n = expect_id p in
        expect_sym p "=";
        let e = parse_expr p in
        let v, w = const_eval m e in
        let w = match width with Some w -> w | None -> w in
        add_param n (v land (if w >= 62 then -1 else (1 lsl w) - 1)) w;
        if accept_sym p "," then decls () else expect_sym p ";"
      in
      decls ();
      items ()
    | Id ("reg" | "wire" as kind) ->
      advance p;
      let width = Option.value (parse_range p) ~default:1 in
      let rec decls () =
        let n = expect_id p in
        Hashtbl.set m.wires ~key:n ~data:width;
        if accept_sym p "=" then begin
          if String.equal kind "reg" then fail "line %d: a reg with an initialiser" (line p);
          let e = parse_expr p in
          Hashtbl.set m.in_alias ~key:n ~data:(in_bits e)
        end;
        if accept_sym p "," then decls () else expect_sym p ";"
      in
      decls ();
      items ()
    | Id "assign" ->
      advance p;
      let l = parse_lhs p in
      expect_sym p "=";
      let e = parse_expr p in
      expect_sym p ";";
      (match l with
       | L_index (("out_data" | "cond_out") as dst, i) ->
         let i, _ = const_eval m i in
         let i = if String.equal dst "cond_out" then cond_code + i else i in
         (match e with
          | E_id n -> Hashtbl.set m.out_alias ~key:n ~data:[| i |]
          | E_index (n, j) ->
            let j, _ = const_eval m j in
            let w = Option.value (Hashtbl.find m.wires n) ~default:(j + 1) in
            let arr = Option.value (Hashtbl.find m.out_alias n) ~default:(Array.create ~len:w (-1)) in
            arr.(j) <- i;
            Hashtbl.set m.out_alias ~key:n ~data:arr
          | _ -> fail "assign out_data[%d] = <reg> expected" i)
       | L_slice ("out_data", a, b) ->
         let a, _ = const_eval m a and b, _ = const_eval m b in
         (match e with
          | E_id n | E_slice (n, _, _) ->
            let w = Option.value (Hashtbl.find m.wires n) ~default:(a - b + 1) in
            let arr = Option.value (Hashtbl.find m.out_alias n) ~default:(Array.create ~len:w (-1)) in
            let sb = match e with E_slice (_, _, sb) -> fst (const_eval m sb) | _ -> 0 in
            for j = 0 to a - b do arr.(sb + j) <- b + j done;
            Hashtbl.set m.out_alias ~key:n ~data:arr
          | _ -> fail "assign out_data[%d:%d] = <reg> expected" a b)
       | L_name n -> Hashtbl.set m.in_alias ~key:n ~data:(in_bits e)
       | L_index (n, _) | L_slice (n, _, _) -> fail "assign to a part of %s is not supported" n);
      items ()
    | Id "always" ->
      advance p;
      let comb =
        if accept_sym p "@*" then true
        else if (expect_sym p "@"; accept_sym p "*") then true
        else begin
          expect_sym p "(";
          let star = accept_sym p "*" in
          let rec to_close () = match peek p with Sym ")" -> advance p | Eof -> fail "unterminated sensitivity list" | _ -> advance p; to_close () in
          to_close ();
          star
        end
      in
      let s = parse_stmt p in
      if comb then (if Option.is_some m.comb then fail "two always @* blocks"; m.comb <- Some s);
      items ()
    | Id ("input" | "output" | "inout" | "parameter" | "integer" | "genvar" | "initial") -> skip_to_semicolon p; items ()
    | Id "function" -> fail "line %d: functions are not supported" (line p)
    | Id "generate" -> fail "line %d: generate blocks are not supported" (line p)
    | Sym ";" -> advance p; items ()
    | _ -> fail "line %d: unexpected token at module level" (line p)
  in
  items ();
  { m with param_order = List.rev !order }

(* ---- lowering to the chroma description ------------------------------- *)

type lowered =
  { chroma : int chroma
  ; state_names : string array
  ; warnings : string list
  }

let lower (m : modul) : lowered =
  let warnings = ref [] in
  let warn fmt = Printf.ksprintf (fun s -> warnings := s :: !warnings) fmt in
  let comb = match m.comb with Some c -> c | None -> fail "no always @* block" in
  let top = match comb with S_block l -> l | s -> [ s ] in
  (* the case over the state register *)
  let before, case, after =
    let rec split acc = function
      | [] -> fail "no case statement in the always block"
      | S_case (sel, items) :: rest ->
        (match sel with E_id ("curr_state" | "state" | "cur_state") -> () | E_id n -> warn "case over %s, not curr_state" n | _ -> ());
        (List.rev acc, items, rest)
      | s :: rest -> split (s :: acc) rest
    in
    split [] top
  in
  (* states: every labelled arm in order; a label is a localparam or a literal *)
  let arms = List.filter_map case ~f:(fun (labels, body) -> Option.map labels ~f:(fun l -> (l, body))) in
  let default_arm = List.find_map case ~f:(fun (labels, body) -> if Option.is_none labels then Some body else None) in
  let label_name = function
    | E_id n -> n
    | E_num (v, _) -> sprintf "S%d" v
    | _ -> fail "a case label must be a name or a number"
  in
  let states = List.concat_map arms ~f:(fun (labels, body) -> List.map labels ~f:(fun l -> (label_name l, l, body))) in
  (* ---- the yosys-prism dialect: legs, inc, spills ----------------------
     A state's transition chain is its if / else if / else over next_state.
     A bare else whose target is the next declared state compiles to inc
     (Dsl.Inc): the hardware then RETURNS to the chain's first state when
     the target matches nothing (the onewire and i2c_slave chromas rely on
     it; the FSM model has the same auto-loop).  Legs beyond the
     two trees spill into extra rows chained by inc, two legs per row, which
     moves every later state up.  Both are reproduced here so that the table
     means what yosys-prism's does; the spill is reported. *)
  let src_names = Array.of_list (List.map states ~f:(fun (n, _, _) -> n)) in
  let n_src = Array.length src_names in
  let src_index n = match Array.findi src_names ~f:(fun _ x -> String.equal x n) with Some (i, _) -> i | None -> fail "%s is not a state of the case statement" n in
  let value_of_label l = fst (const_eval m l) in
  let src_index_of_value v =
    match List.findi states ~f:(fun _ (_, l, _) -> value_of_label l = v) with
    | Some (i, _) -> i
    | None -> fail "next_state = %d names no state of the case statement" v
  in
  let rec has_next = function
    | S_assign (L_name "next_state", _) -> true
    | S_block l -> List.exists l ~f:has_next
    | S_if (_, t, e) -> has_next t || Option.value_map e ~default:false ~f:has_next
    | _ -> false
  in
  (* the target of a leg whose transition is one plain assignment *)
  let rec plain_target = function
    | S_assign (L_name "next_state", E_id "curr_state") -> None
    | S_assign (L_name "next_state", E_id n) when Array.mem src_names n ~equal:String.equal -> Some (src_index n)
    | S_assign (L_name "next_state", e) -> Some (src_index_of_value (fst (const_eval m e)))
    | S_block l -> (match List.filter l ~f:has_next with [ s ] -> plain_target s | _ -> None)
    | _ -> None
  in
  let rec legs_of = function
    | S_if (c, t, None) -> [ (Some c, t) ]
    | S_if (c, t, Some (S_if _ as e)) -> (Some c, t) :: legs_of e
    | S_if (c, t, Some e) -> [ (Some c, t); (None, e) ]
    | _ -> []
  in
  let stmts_of = function S_block l -> l | s -> [ s ] in
  (* per source state: statements before the chain, the legs, statements
     after, whether the bare else is an inc, the number of spilled rows *)
  let info = Array.of_list (List.mapi states ~f:(fun i (_, _, body) ->
    let stmts = stmts_of body in
    let chains = List.filter stmts ~f:(function S_if _ as s -> has_next s | _ -> false) in
    match chains with
    | [] -> (stmts, [], [], false, 0)
    | _ ->
      let chain = List.last_exn chains in
      if List.length chains > 1 then warn "%s: several if statements carry transitions; the last one is the chain" src_names.(i);
      let before = List.take_while stmts ~f:(fun s -> not (phys_equal s chain)) in
      let after = List.tl_exn (List.drop_while stmts ~f:(fun s -> not (phys_equal s chain))) in
      let legs = legs_of chain in
      let conds = List.filter legs ~f:(fun (c, _) -> Option.is_some c) in
      let bare = List.find legs ~f:(fun (c, _) -> Option.is_none c) in
      (* yosys-prism's rule compares localparam VALUES: inc when the bare
         else's target is the current state's value + 1 (and there is a
         conditional leg).  The hardware's inc goes to the next ROW, so when
         the two disagree yosys-prism miscompiles; here it is a tree *)
      let inc = match bare with
        | Some (_, b) ->
          (not (List.is_empty conds))
          && (match plain_target b with
              | Some t ->
                let by_value = value_of_label (let (_, l, _) = List.nth_exn states t in l) = value_of_label (let (_, l, _) = List.nth_exn states i in l) + 1 in
                if by_value && t <> i + 1 then
                  warn "%s: the bare else goes to %s (localparam value + 1 but not the next row): yosys-prism emits inc into the wrong row here; compiled as a tree" src_names.(i) src_names.(t);
                if (not by_value) && t = i + 1 then
                  warn "%s: the bare else goes to the next row %s, whose localparam is not value + 1: yosys-prism compiles it as a tree (no auto-loop); so does this" src_names.(i) src_names.(t);
                by_value && t = i + 1
              | None -> false)
        | None -> false in
      let nlegs = List.length conds + (if Option.is_some bare && not inc then 1 else 0) in
      let spill = Int.max 0 ((nlegs - 1) / 2) in
      (before, legs, after, inc, spill)))
  in
  let row0 = Array.create ~len:n_src 0 in
  let total = ref 0 in
  Array.iteri info ~f:(fun i (_, _, _, _, spill) -> row0.(i) <- !total; total := !total + 1 + spill);
  let n_states = !total in
  let state_names = Array.create ~len:n_states "" in
  Array.iteri info ~f:(fun i (_, _, _, _, spill) ->
    state_names.(row0.(i)) <- src_names.(i);
    if spill > 0 then
      warn "%s has %d conditional legs: %d spilled row%s after it (a two-clock poll; every later state moves up by %d)"
        src_names.(i) (List.length (let (_, legs, _, _, _) = info.(i) in List.filter legs ~f:(fun (c, _) -> Option.is_some c))) spill (if spill = 1 then "" else "s") spill;
    for k = 1 to spill do state_names.(row0.(i) + k) <- sprintf "%s(spill %d)" src_names.(i) k done);
  let index_of_name n = row0.(src_index n) in
  let index_of_value v = row0.(src_index_of_value v) in
  (* localparam values vs rows *)
  List.iteri states ~f:(fun i (n, l, _) ->
    let v = value_of_label l in
    if v <> row0.(i) then
      warn "%s: localparam = %d but it is row %d (case order%s; yosys-prism writes the same row)" n v row0.(i)
        (if row0.(i) <> i then " plus the spilled rows before it" else ""));
  (* signals *)
  let input_sig bits = Signal.concat_lsb (Array.to_list (Array.map bits ~f:Tinyqv.input)) in
  let rec sig_of (e : expr) : Signal.t =
    let open Signal in
    match e with
    | E_num (v, w) -> of_int ~width:(Option.value w ~default:32) v
    | E_id n ->
      (match Hashtbl.find m.in_alias n with
       | Some bits -> input_sig bits
       | None ->
         (match Hashtbl.find m.params n with
          | Some pm -> of_int ~width:pm.p_width pm.p_value
          | None -> fail "%s is neither an input alias nor a localparam" n))
    | E_index ("in_data", i) -> Tinyqv.input (fst (const_eval m i))
    | E_slice ("in_data", a, b) ->
      let a = fst (const_eval m a) and b = fst (const_eval m b) in
      concat_lsb (List.init (a - b + 1) ~f:(fun j -> Tinyqv.input (b + j)))
    | E_index (n, i) ->
      (match Hashtbl.find m.in_alias n with
       | Some bits -> Tinyqv.input bits.(fst (const_eval m i))
       | None -> let v, w = const_eval m e in of_int ~width:w v)
    | E_slice (n, a, b) ->
      (match Hashtbl.find m.in_alias n with
       | Some bits -> let a = fst (const_eval m a) and b = fst (const_eval m b) in concat_lsb (List.init (a - b + 1) ~f:(fun j -> Tinyqv.input bits.(b + j)))
       | None -> let v, w = const_eval m e in of_int ~width:w v)
    | E_unop ("!", x) -> ~:(truth (sig_of x))
    | E_unop ("~", x) -> ~:(sig_of x)
    | E_unop (op, _) -> fail "unary %s is not supported on signals" op
    | E_binop (op, a, b) ->
      let sa = sig_of a and sb = sig_of b in
      let w = Int.max (width sa) (width sb) in
      let sa' = uresize sa w and sb' = uresize sb w in
      (match op with
       | "&&" -> truth sa &: truth sb
       | "||" -> truth sa |: truth sb
       | "&" -> sa' &: sb'
       | "|" -> sa' |: sb'
       | "^" -> sa' ^: sb'
       | "==" -> sa' ==: sb'
       | "!=" -> sa' <>: sb'
       | _ -> fail "operator %s is not supported on signals" op)
    | E_cond (c, a, b) ->
      let sa = sig_of a and sb = sig_of b in
      let w = Int.max (width sa) (width sb) in
      mux2 (truth (sig_of c)) (uresize sa w) (uresize sb w)
    | E_concat es -> concat_msb (List.map es ~f:sig_of)
    | E_repl (n, e) -> let n = fst (const_eval m n) in repeat (sig_of e) n
  (* Verilog truth of a vector: any bit set *)
  and truth s = if Signal.width s = 1 then s else Signal.reduce ~f:Signal.( |: ) (Signal.bits_lsb s) in
  let ctrl_reg = ref None and pinmux_reg = ref None in
  (* one Verilog assignment -> DSL statements *)
  let rec lower_stmt (s : stmt) : int Dsl.stmt list =
    match s with
    | S_empty -> []
    | S_nb_assign _ -> fail "a non-blocking assignment in the always @* block"
    | S_block l -> List.concat_map l ~f:lower_stmt
    | S_if (c, t, e) ->
      [ If (truth (sig_of c), lower_stmt t, match e with Some e -> lower_stmt e | None -> []) ]
    | S_case _ -> fail "a nested case statement"
    | S_assign (l, e) ->
      let name = match l with L_name n | L_index (n, _) | L_slice (n, _, _) -> n in
      (match name with
       | "next_state" ->
         (match e with
          | E_id "curr_state" -> []                         (* the stay default *)
          | E_id n when Array.mem state_names n ~equal:String.equal -> [ Next (index_of_name n) ]
          | _ -> let v, _ = const_eval m e in [ Next (index_of_value v) ])
       | "ctrl_reg" -> ctrl_reg := Some (fst (const_eval m e)); []
       | "pinmux_reg" -> pinmux_reg := Some (fst (const_eval m e)); []
       | "cond_out" ->
         let v = sig_of e in
         (match l with
          | L_index (_, i) -> [ Set (Cond (fst (const_eval m i)), Signal.uresize v 1) ]
          | L_name _ -> List.init (Signal.width v) ~f:(fun k -> Set (Cond k, Signal.bit v k))
          | L_slice (_, a, b) -> let a = fst (const_eval m a) and b = fst (const_eval m b) in
            List.init (a - b + 1) ~f:(fun j -> Set (Cond (b + j), Signal.bit v j)))
       | _ ->
         (match Hashtbl.find m.out_alias name with
          | None -> fail "%s is assigned but drives no out_data bit (assign out_data[k] = %s missing)" name name
          | Some bits ->
            let v = sig_of e in
            let target k = if k >= cond_code then Cond (k - cond_code) else Static k in
            let set j k = if k < 0 then [] else [ Set (target k, Signal.bit (Signal.uresize v (Int.max (Signal.width v) (j + 1))) j) ] in
            (match l with
             | L_name _ -> List.concat (List.init (Array.length bits) ~f:(fun j -> set j bits.(j)))
             | L_index (_, i) -> let i = fst (const_eval m i) in set 0 bits.(i) |> List.map ~f:(function Set (o, _) -> Set (o, Signal.uresize v 1) | s -> s)
             | L_slice (_, a, b) -> let a = fst (const_eval m a) and b = fst (const_eval m b) in
               List.concat (List.init (a - b + 1) ~f:(fun j -> set j bits.(b + j))))))
  in
  let globals = List.concat_map before ~f:lower_stmt in
  let after_l = List.concat_map after ~f:lower_stmt in
  let bodies = Array.create ~len:n_states [] in
  Array.iteri info ~f:(fun i (before_s, legs, after_s, inc, spill) ->
    let before_l = List.concat_map before_s ~f:lower_stmt in
    let after_s = List.concat_map after_s ~f:lower_stmt @ after_l in
    let lower_leg (_, s) = lower_stmt s in
    (* the legs as nested ifs; [tail] is what happens when none of them fires *)
    let rec chain legs tail =
      match legs with
      | [] -> tail
      | [ (None, b) ] -> if inc then List.map (lower_leg (None, b)) ~f:(function Next _ -> Inc | s -> s) else lower_leg (None, b)
      | (Some c, t) :: rest -> [ If (truth (sig_of c), lower_leg (Some c, t), chain rest tail) ]
      | (None, _) :: _ -> fail "%s: an else that is not the last leg" src_names.(i)
    in
    (* an inc else: the hardware's inc, auto-loop included (Dsl.Inc) *)
    let lower_bare (b : stmt) = List.map (lower_stmt b) ~f:(function Next _ -> Inc | s -> s) in
    if spill = 0 then
      bodies.(row0.(i)) <- before_l @ chain legs [] @ after_s
    else begin
      let conds = List.filter legs ~f:(fun (c, _) -> Option.is_some c) in
      let bare = List.find legs ~f:(fun (c, _) -> Option.is_none c) in
      (* two legs per row; a bare else that is a tree is one of them, an inc
         else closes the last row; the rows chain by inc *)
      let tree_legs = conds @ (match bare with Some b when not inc -> [ b ] | _ -> []) in
      let rec chunks = function [] -> [] | a :: b :: rest -> [ a; b ] :: chunks rest | [ a ] -> [ [ a ] ] in
      let rows = chunks tree_legs in
      let n_rows = List.length rows in
      List.iteri rows ~f:(fun k chunk ->
        let last = k = n_rows - 1 in
        let tail = if last then (match bare with Some b when inc -> lower_bare (snd b) | _ -> []) else [ Inc ] in
        bodies.(row0.(i) + k) <- before_l @ chain chunk tail @ after_s)
    end);
  let default_next =
    match default_arm with
    | None -> warn "no default arm: undefined states fall to state 0"; 0
    | Some body ->
      (match List.find_map (lower_stmt body) ~f:(function Next s -> Some s | _ -> None) with
       | Some s -> s
       | None -> 0)
  in
  let ctrl_reg = match !ctrl_reg with Some v -> v | None -> warn "ctrl_reg is never assigned: CFG0 = 0"; 0 in
  let pinmux_reg = match !pinmux_reg with Some v -> v | None -> warn "pinmux_reg is never assigned: PINMUX = 0x1FFFFF"; 0x1FFFFF in
  let states_module : (module State with type t = int) =
    (module struct
      type t = int
      let sexp_of_t i = Sexp.Atom state_names.(i)
      let compare = Int.compare
      let all = List.init n_states ~f:Fn.id
    end)
  in
  { chroma =
      { name = m.m_name; states = states_module; ctrl_reg; pinmux_reg
      ; globals; body = (fun s -> bodies.(s)); default_next }
  ; state_names
  ; warnings = List.rev !warnings
  }

let load (file : string) : lowered =
  let text = In_channel.read_all file in
  let m = parse_module text in
  lower m
