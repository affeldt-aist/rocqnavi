let with_temp_dot content f =
  let path = Filename.temp_file "test" ".dot" in
  let write () =
    let oc = open_out path in
    output_string oc content;
    close_out oc
  in
  write ();
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)

let read_file path =
  let ic = open_in path in
  Fun.protect ~finally:(fun () -> close_in ic)
    (fun () -> really_input_string ic (in_channel_length ic))

let grep ~needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i =
    i + nlen <= hlen && (String.sub haystack i nlen = needle || loop (i + 1))
  in
  nlen = 0 || loop 0

let count ~needle haystack =
  let nlen = String.length needle and hlen = String.length haystack in
  let rec loop i n =
    if i + nlen > hlen then n
    else if String.sub haystack i nlen = needle then loop (i + 1) (n + 1)
    else loop (i + 1) n
  in
  loop 0 0

(* Captures everything written to stderr (e.g. by Log.warn) while running [f]. *)
let with_captured_stderr f =
  let path = Filename.temp_file "test" ".stderr" in
  let saved_stderr = Unix.dup Unix.stderr in
  let capture_fd = Unix.openfile path [Unix.O_WRONLY; Unix.O_CREAT; Unix.O_TRUNC] 0o600 in
  Unix.dup2 capture_fd Unix.stderr;
  Unix.close capture_fd;
  let restore () =
    Unix.dup2 saved_stderr Unix.stderr;
    Unix.close saved_stderr
  in
  let result = Fun.protect ~finally:restore f in
  let stderr = read_file path in
  Sys.remove path;
  (result, stderr)

(* Saving and reloading must produce a file the real Dot parser itself still accepts. *)
let save_and_reload dot embed_dot =
  with_temp_dot dot (fun path ->
      let t = Hbgraph.load path |> embed_dot in
      Hbgraph.save path t;
      let content = read_file path in
      ignore (Hbgraph.load path); (* must not raise: output is valid Dot syntax *)
      content)

let test_target_blank_attribute_always_added () =
  let content = save_and_reload "digraph Hierarchy {\nA -> B;\n}\n" (Hbgraph.embed_urls []) in
  Alcotest.(check bool) {|node [target="_blank"] present|} true
    (grep ~needle:{|node [target="_blank"]|} content)

let test_bare_name_match () =
  let content =
    save_and_reload "digraph Hierarchy {\nA -> B;\n}\n"
      (Hbgraph.embed_urls [("Mod", "B.pack_")])
  in
  Alcotest.(check bool) "declares bare name B with its URL" true
    (grep ~needle:{|B [label="B", URL="Mod.html#B"]|} content)

let test_one_level_qualified_match () =
  (* Only the file-qualified "eqtype_Equality" is used, not bare "Equality". *)
  let content =
    save_and_reload "digraph Hierarchy {\neqtype_Equality -> Other;\n}\n"
      (Hbgraph.embed_urls [("mathcomp.boot.eqtype", "Equality.pack_")])
  in
  Alcotest.(check bool) "picks the file-qualified node name" true
    (grep ~needle:{|eqtype_Equality [label="Equality", URL="mathcomp.boot.eqtype.html#Equality"]|}
       content);
  Alcotest.(check bool) "does not also declare the bare name" false
    (grep ~needle:{|"Equality" [label|} content)

let test_two_level_qualified_match () =
  (* Neither "Name" nor "pkg_Name" is used anywhere; only "lib_pkg_Name" is. *)
  let content =
    save_and_reload "digraph Hierarchy {\nlib_pkg_Name -> Other;\n}\n"
      (Hbgraph.embed_urls [("mathcomp.lib.pkg", "Name.pack_")])
  in
  Alcotest.(check bool) "climbs the qualification ladder two levels" true
    (grep ~needle:{|lib_pkg_Name [label="Name", URL="mathcomp.lib.pkg.html#Name"]|} content)

let test_no_match_adds_no_orphan_node () =
  (* Mirrors Monoid.MulLaw: unused in any qualified form, so no node is added. *)
  let content =
    save_and_reload "digraph Hierarchy {\nA -> B;\n}\n"
      (Hbgraph.embed_urls [("mathcomp.boot.bigop", "Monoid.MulLaw.pack_")])
  in
  Alcotest.(check bool) "no declaration for an unused name is added" false
    (grep ~needle:"MulLaw" content)

let test_dotted_name_becomes_underscored_bare_name () =
  let content =
    save_and_reload "digraph Hierarchy {\nMonoid_AddLaw -> Other;\n}\n"
      (Hbgraph.embed_urls [("mathcomp.boot.bigop", "Monoid.AddLaw.pack_")])
  in
  Alcotest.(check bool) "dots in the HB path become underscores" true
    (grep ~needle:{|Monoid_AddLaw [label="Monoid.AddLaw", URL="mathcomp.boot.bigop.html#Monoid.AddLaw"]|}
       content)

let test_matches_a_node_anywhere_in_an_edge_chain () =
  let content =
    save_and_reload "digraph Hierarchy {\nA -> B -> C;\n}\n"
      (Hbgraph.embed_urls [("Mod", "C.pack_")])
  in
  Alcotest.(check bool) "the last node of a chained edge statement is seen" true
    (grep ~needle:{|C [label="C", URL="Mod.html#C"]|} content)

let test_each_hb_def_declared_exactly_once () =
  let content =
    save_and_reload "digraph Hierarchy {\nA -> B;\n}\n"
      (Hbgraph.embed_urls [("Mod", "B.pack_")])
  in
  Alcotest.(check int) {|B [label=...] appears exactly once|} 1
    (count ~needle:{|B [label="B"|} content)

let test_non_pack_definitions_are_ignored () =
  (* A non-".pack_" definition must never be mistaken for an HB structure. *)
  let content =
    save_and_reload "digraph Hierarchy {\nA -> eq_refl;\n}\n"
      (Hbgraph.embed_urls [("Mod", "eq_refl")])
  in
  Alcotest.(check bool) "a non-HB definition gets no URL" false
    (grep ~needle:{|eq_refl [label|} content)

let test_warns_once_per_node_with_no_url () =
  let (_, stderr) =
    with_captured_stderr (fun () ->
        save_and_reload "digraph Hierarchy {\nA -> B;\n}\n" (Hbgraph.embed_urls []))
  in
  Alcotest.(check int) "warns for every unmatched node" 2 (count ~needle:"Warning:" stderr);
  List.iter (fun node ->
      Alcotest.(check bool) ("a warning mentions " ^ node) true (grep ~needle:node stderr))
    ["A"; "B"]

let test_all_defs_can_be_passed_unfiltered () =
  (* Passing every definition, unfiltered, still only matches real nodes. *)
  let content =
    save_and_reload "digraph Hierarchy {\nA -> B;\n}\n"
      (Hbgraph.embed_urls [("Mod", "eq_refl"); ("Mod", "B.pack_"); ("Mod", "unrelated_lemma")])
  in
  Alcotest.(check bool) "the HB structure among unrelated defs is still found" true
    (grep ~needle:{|B [label="B", URL="Mod.html#B"]|} content)

let test_non_digraph_uses_edge_operator () =
  let content = save_and_reload "graph G {\nA -- B;\n}\n" (Hbgraph.embed_urls []) in
  Alcotest.(check bool) "preserves the non-digraph -- operator" true
    (grep ~needle:"A -- B" content);
  Alcotest.(check bool) "does not introduce a digraph -> operator" false
    (grep ~needle:"->" content)

let test_existing_attributes_are_preserved () =
  let content =
    save_and_reload {|digraph Hierarchy {
A [shape="box", color="lightgray"];
A -> B;
}
|} (Hbgraph.embed_urls [])
  in
  Alcotest.(check bool) "pre-existing node attributes survive the round trip" true
    (grep ~needle:{|shape="box"|} content && grep ~needle:{|color="lightgray"|} content)

let test_quoted_ids_with_special_characters_round_trip () =
  (* Exercises the printer's own string escaping, not the HB-matching logic. *)
  let dot = {|digraph Hierarchy {
"a \"quoted\" name" -> "plain";
}
|} in
  with_temp_dot dot (fun path ->
      let t = Hbgraph.load path in
      Hbgraph.save path t;
      (* The real Dot parser must still accept our escaped output. *)
      ignore (Hbgraph.load path);
      let content = read_file path in
      Alcotest.(check bool) {|re-escapes the embedded double quote|} true
        (grep ~needle:{|\"quoted\"|} content))

let tests = [
  Alcotest.test_case {|node [target="_blank"] is always added|} `Quick
    test_target_blank_attribute_always_added;
  Alcotest.test_case "bare name match" `Quick test_bare_name_match;
  Alcotest.test_case "one-level file-qualified match" `Quick test_one_level_qualified_match;
  Alcotest.test_case "two-level qualified match" `Quick test_two_level_qualified_match;
  Alcotest.test_case "no match adds no orphan node" `Quick test_no_match_adds_no_orphan_node;
  Alcotest.test_case "dotted name becomes underscored bare name" `Quick
    test_dotted_name_becomes_underscored_bare_name;
  Alcotest.test_case "matches a node anywhere in an edge chain" `Quick
    test_matches_a_node_anywhere_in_an_edge_chain;
  Alcotest.test_case "each HB def is declared exactly once" `Quick
    test_each_hb_def_declared_exactly_once;
  Alcotest.test_case "non-pack definitions are ignored" `Quick
    test_non_pack_definitions_are_ignored;
  Alcotest.test_case "all defs can be passed unfiltered" `Quick
    test_all_defs_can_be_passed_unfiltered;
  Alcotest.test_case "warns once per node with no URL" `Quick
    test_warns_once_per_node_with_no_url;
  Alcotest.test_case "non-digraph uses the -- edge operator" `Quick
    test_non_digraph_uses_edge_operator;
  Alcotest.test_case "existing node attributes are preserved" `Quick
    test_existing_attributes_are_preserved;
  Alcotest.test_case "quoted ids with special characters round-trip" `Quick
    test_quoted_ids_with_special_characters_round_trip;
]
