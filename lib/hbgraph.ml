open Common
open Graph.Dot_ast
module StringSet = Set.Make (String)

type t = Graph.Dot_ast.file

let load dot_file : t = Graph.Dot.parse_dot_ast dot_file

let id_string = function
  | Ident s | Number s | String s | Html s -> s

let node_names_of_node = function
  | NodeId (id, _port) -> [id_string id]
  | NodeSub _ -> []

let used_node_names (t : t) =
  List.fold_left (fun acc -> function
      | Node_stmt ((id, _port), _attrs) -> StringSet.add (id_string id) acc
      | Edge_stmt (n1, ns, _attrs) ->
         List.concat_map node_names_of_node (n1 :: ns)
         |> List.fold_left (fun acc n -> StringSet.add n acc) acc
      | Attr_graph _ | Attr_node _ | Attr_edge _ | Equal _ | Subgraph _ -> acc)
    StringSet.empty t.stmts

let hb_struct_name path =
  let suffix = ".pack_" in
  if String.ends_with ~suffix path then
    Some (String.sub path 0 (String.length path - String.length suffix))
  else None

(* Candidate node names HB.graph could use, e.g. Equality -> eqtype_Equality. *)
let node_name_candidates (mod_, name) =
  let bare_name = String.map (function '.' -> '_' | c -> c) name in
  let rec candidates suffix = function
    | [] -> []
    | part :: rest ->
       let suffix = part :: suffix in
       (String.concat "_" suffix ^ "_" ^ bare_name) :: candidates suffix rest
  in
  bare_name :: candidates [] (String.split_on_char '.' mod_ |> List.rev)

(* [defs] is every known definition; HB structures are found by exact match, not pre-filtering. *)
let embed_urls defs (t : t) =
  let url_by_node_name =
    List.fold_left (fun acc (mod_, path) ->
        match hb_struct_name path with
        | None -> acc
        | Some name ->
           List.fold_left (fun acc node_name -> (node_name, (name, mod_)) :: acc) acc
             (node_name_candidates (mod_, name)))
      [] defs
  in
  let node_stmt_of_url node_name (name, mod_) =
    let url = mod_ ^ ".html#" ^ name in
    Node_stmt ((Ident node_name, None),
               [[(Ident "label", Some (String name)); (Ident "URL", Some (String url))]])
  in
  let new_node_stmts =
    StringSet.elements (used_node_names t)
    |> List.filter_map (fun node_name ->
           match List.assoc_opt node_name url_by_node_name with
           | Some url -> Some (node_stmt_of_url node_name url)
           | None ->
              Log.warn (!%"Hbgraph.embed_urls: no HB definition found: %s" node_name);
              None)
  in
  let target_stmt = Attr_node [[(Ident "target", Some (String "_blank"))]] in
  { t with stmts = target_stmt :: (t.stmts @ new_node_stmts) }

let escape_dot_string s =
  let buf = Buffer.create (String.length s) in
  String.iter (fun c ->
      if c = '"' || c = '\\' then Buffer.add_char buf '\\';
      Buffer.add_char buf c)
    s;
  Buffer.contents buf

let string_of_id = function
  | Ident s | Number s -> s
  | String s -> "\"" ^ escape_dot_string s ^ "\""
  | Html s -> "<" ^ s ^ ">"

let string_of_compass_pt = function
  | N -> "n" | Ne -> "ne" | E -> "e" | Se -> "se"
  | S -> "s" | Sw -> "sw" | W -> "w" | Nw -> "nw"

let string_of_port = function
  | PortId (id, None) -> ":" ^ string_of_id id
  | PortId (id, Some cp) -> ":" ^ string_of_id id ^ ":" ^ string_of_compass_pt cp
  | PortC cp -> ":" ^ string_of_compass_pt cp

let string_of_node_id (id, port) =
  string_of_id id ^ (match port with None -> "" | Some p -> string_of_port p)

let string_of_attr_group group =
  "[" ^ (List.map (fun (k, v) ->
             match v with
             | None -> string_of_id k
             | Some v -> string_of_id k ^ "=" ^ string_of_id v)
           group
         |> String.concat ", ")
  ^ "]"

let string_of_attr_list attrs =
  attrs |> List.map string_of_attr_group |> String.concat " "

let string_of_file (t : t) =
  let edgeop = if t.digraph then "->" else "--" in
  let rec string_of_node = function
    | NodeId nid -> string_of_node_id nid
    | NodeSub sg -> string_of_subgraph sg
  and string_of_subgraph = function
    | SubgraphId id -> "subgraph " ^ string_of_id id
    | SubgraphDef (id_opt, stmts) ->
       "subgraph "
       ^ (match id_opt with None -> "" | Some id -> string_of_id id ^ " ")
       ^ "{\n" ^ string_of_stmts stmts ^ "\n}"
  and string_of_stmt = function
    | Node_stmt (nid, attrs) ->
       string_of_node_id nid
       ^ (if attrs = [] then "" else " " ^ string_of_attr_list attrs)
       ^ ";"
    | Edge_stmt (n1, ns, attrs) ->
       String.concat (" " ^ edgeop ^ " ") (List.map string_of_node (n1 :: ns))
       ^ (if attrs = [] then "" else " " ^ string_of_attr_list attrs)
       ^ ";"
    | Attr_graph attrs -> "graph " ^ string_of_attr_list attrs ^ ";"
    | Attr_node attrs -> "node " ^ string_of_attr_list attrs ^ ";"
    | Attr_edge attrs -> "edge " ^ string_of_attr_list attrs ^ ";"
    | Equal (a, b) -> string_of_id a ^ " = " ^ string_of_id b ^ ";"
    | Subgraph sg -> string_of_subgraph sg ^ ";"
  and string_of_stmts stmts =
    stmts |> List.map string_of_stmt |> String.concat "\n"
  in
  (if t.strict then "strict " else "")
  ^ (if t.digraph then "digraph " else "graph ")
  ^ (match t.id with None -> "" | Some id -> string_of_id id ^ " ")
  ^ "{\n" ^ string_of_stmts t.stmts ^ "\n}\n"

let save dot_file t =
  Common.file_using_w dot_file (fun ch -> output_string ch (string_of_file t))
