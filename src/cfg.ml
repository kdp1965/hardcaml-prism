(* The yosys-prism target description (tinyqv32.cfg): a tiny JSON-like
   format with `#` comments, `key: value` pairs, `{ }` objects and `[ ]`
   lists.  Read at run time so this compiler and the Verilog one agree on
   the shape of the machine and the layout of the STEW word. *)

open Core

type value =
  | Str of string
  | Int of int
  | Bool of bool
  | List of value list
  | Obj of (string * value) list
[@@deriving sexp_of]

(* ---- tokenizer ------------------------------------------------------ *)

type token = Punct of char | Word of string | Quoted of string

let tokenize text =
  let n = String.length text in
  let toks = ref [] in
  let i = ref 0 in
  while !i < n do
    let c = text.[!i] in
    if Char.is_whitespace c then incr i
    else if Char.equal c '#' then begin
      while !i < n && not (Char.equal text.[!i] '\n') do incr i done
    end
    else if String.mem "{}[]:," c then begin
      toks := Punct c :: !toks;
      incr i
    end
    else if Char.equal c '"' then begin
      let j = ref (!i + 1) in
      while !j < n && not (Char.equal text.[!j] '"') do incr j done;
      toks := Quoted (String.sub text ~pos:(!i + 1) ~len:(!j - !i - 1)) :: !toks;
      i := !j + 1
    end
    else begin
      let j = ref !i in
      while !j < n && (Char.is_alphanum text.[!j] || String.mem "_-." text.[!j]) do incr j done;
      if !j = !i then failwithf "cfg: unexpected character %C" c ();
      toks := Word (String.sub text ~pos:!i ~len:(!j - !i)) :: !toks;
      i := !j
    end
  done;
  List.rev !toks

(* ---- parser --------------------------------------------------------- *)

let rec parse_value toks =
  match toks with
  | Quoted s :: rest -> Str s, rest
  | Word "true" :: rest -> Bool true, rest
  | Word "false" :: rest -> Bool false, rest
  | Word w :: rest -> (match Int.of_string_opt w with Some v -> Int v, rest | None -> Str w, rest)
  | Punct '{' :: rest -> parse_pairs rest []
  | Punct '[' :: rest -> parse_list rest []
  | Punct c :: _ -> failwithf "cfg: unexpected %C" c ()
  | [] -> failwith "cfg: unexpected end of file"

and parse_list toks acc =
  match toks with
  | Punct ']' :: rest -> List (List.rev acc), rest
  | Punct ',' :: rest -> parse_list rest acc
  | _ ->
    let v, rest = parse_value toks in
    parse_list rest (v :: acc)

and parse_pairs toks acc =
  match toks with
  | Punct '}' :: rest -> Obj (List.rev acc), rest
  | Punct ',' :: rest -> parse_pairs rest acc
  | (Word k | Quoted k) :: Punct ':' :: rest ->
    let v, rest = parse_value rest in
    parse_pairs rest ((k, v) :: acc)
  | _ -> failwith "cfg: expected `key: value`"

let parse text =
  let rec top toks acc =
    match toks with
    | [] -> Obj (List.rev acc)
    | Punct ',' :: rest -> top rest acc
    | (Word k | Quoted k) :: Punct ':' :: rest ->
      let v, rest = parse_value rest in
      top rest ((k, v) :: acc)
    | _ -> failwith "cfg: expected `key: value` at top level"
  in
  top (tokenize text) []

(* ---- accessors ------------------------------------------------------ *)

let field v k =
  match v with
  | Obj kvs -> (match List.Assoc.find kvs ~equal:String.equal k with Some v -> v | None -> failwithf "cfg: no field %s" k ())
  | _ -> failwithf "cfg: %s: not an object" k ()

let field_opt v k = match v with Obj kvs -> List.Assoc.find kvs ~equal:String.equal k | _ -> None
let int v = match v with Int i -> i | _ -> failwith "cfg: expected an integer"
let str v = match v with Str s -> s | _ -> failwith "cfg: expected a string"
let list v = match v with List l -> l | _ -> failwith "cfg: expected a list"

(* ---- the target ----------------------------------------------------- *)

type component =
  { lut_size : int        (* inputs of the LUT *)
  ; wires : int list      (* the virtual wires it reads, LUT index bit i = wire i *)
  }
[@@deriving sexp_of]

type t =
  { file : string
  ; title : string
  ; states : int
  ; stew_size : int
  ; mux_size : int
  ; mux_count : int
  ; unused_input : int
  ; wiremap : int array            (* virtual wire -> mux *)
  ; trees : component list         (* static decision trees, highest priority first *)
  ; conds : component list         (* conditional-output LUTs *)
  ; inc_pos : int list
  ; mux_pos : int list             (* mux k select = bits k*mux_size .. *)
  ; jmp_pos : int list list        (* per tree *)
  ; out_pos : int list list        (* per tree, then the default outputs last *)
  ; lut_pos : int list list        (* per tree, then per cond *)
  }
[@@deriving sexp_of]

let n_outputs t = List.length (List.hd_exn t.out_pos)
let n_trees t = List.length t.trees
let n_conds t = List.length t.conds
let n_inputs t = 1 lsl t.mux_size

let positions item =
  match field_opt item "bits" with
  | Some bits -> List.map (list bits) ~f:int
  | None ->
    let off = int (field item "offset") and size = int (field item "size") in
    List.init size ~f:(fun i -> off + i)

let of_string ~file text =
  let v = parse text in
  let muxes = field v "muxes" in
  let mux_size = int (field muxes "size") and mux_count = int (field muxes "count") in
  let unused_input = match field_opt muxes "unused" with Some u -> int u | None -> 0 in
  let dt = field v "decision-tree" in
  let component c =
    let size = int (field c "size") and off = int (field c "offset") in
    { lut_size = size; wires = List.init size ~f:(fun i -> off + i) }
  in
  let trees = List.map (list (field dt "static-components")) ~f:component in
  let conds = List.map (list (field dt "conditional-components")) ~f:component in
  let max_wire =
    List.fold (trees @ conds) ~init:0 ~f:(fun m c -> List.fold c.wires ~init:m ~f:Int.max)
  in
  let wiremap = Array.init (max_wire + 1) ~f:(fun w -> if w < mux_count then w else -1) in
  List.iter (list (field v "wiremap")) ~f:(fun pair ->
    match list pair with
    | [ w; m ] -> wiremap.(int w) <- int m
    | _ -> failwith "cfg: wiremap entries are [wire, mux]");
  Array.iteri wiremap ~f:(fun w m -> if m < 0 then failwithf "cfg: virtual wire %d has no mux" w ());
  let stew = field v "stew" in
  let items = list (field stew "items") in
  let of_type ty = List.filter items ~f:(fun it -> String.equal (str (field it "type")) ty) |> List.map ~f:positions in
  let inc_pos = List.hd_exn (of_type "inc") and mux_pos = List.hd_exn (of_type "mux") in
  let jmp_pos = of_type "jmp" and out_pos = of_type "out" and lut_pos = of_type "cfg" in
  if List.length jmp_pos <> List.length trees then failwith "cfg: one jmp item per static component expected";
  if List.length out_pos <> List.length trees + 1 then failwith "cfg: one out item per tree plus the default expected";
  if List.length lut_pos <> List.length trees + List.length conds then failwith "cfg: one cfg item per LUT expected";
  if List.length mux_pos <> mux_size * mux_count then failwith "cfg: mux item size <> size * count";
  { file
  ; title = (match field_opt v "title" with Some t -> str t | None -> file)
  ; states = int (field stew "count")
  ; stew_size = int (field stew "size")
  ; mux_size
  ; mux_count
  ; unused_input
  ; wiremap
  ; trees
  ; conds
  ; inc_pos
  ; mux_pos
  ; jmp_pos
  ; out_pos
  ; lut_pos
  }

let load file = of_string ~file:(Filename.basename file) (In_channel.read_all file)

(* the muxes a component reads, in LUT index order *)
let muxes_of t (c : component) = List.map c.wires ~f:(fun w -> t.wiremap.(w))
