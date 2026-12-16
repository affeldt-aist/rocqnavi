open Common
open Env

type t = string

(* The tooltip is positioned relative to the single word that triggers it
   (see .tooltip/.tooltip-area in resources/rocqnavi.css), so its positioned
   ancestor must be inline to flow within the running source text. HTML has
   no inline element whose content model permits block children (<ul>, <hr>,
   <p>), so this CSS-only per-word tooltip inherently nests flow content
   inside a <span>. Suppress just this known, accepted violation. *)
let span_of_tooltip_area content =
  let disable_comment =
    if grep "<ul" content || grep "<hr" content || grep "<p>" content then
      {|<!-- html-validate-disable-block element-permitted-content -->|}
    else ""
  in
  !%{|<span class="tooltip-area">%s%s</span>|} disable_comment content

let tag_with_tooltip tagname name classes tooltip_content display_text =
  let tooltip = span_of_tooltip_area tooltip_content in
  let linked_text =
    !%{|<a href="#%s" class="id">%s</a>|} name (html_escaped display_text)
  in
  !%{|<%s name="%s" class="%s tooltip">%s%s</%s>|} tagname name classes
    linked_text tooltip tagname

let lookup_type_info conn id loc =
  let position = Lexing.(loc.pos_lnum - 1, loc.pos_cnum - loc.pos_bol + 1) in
  let filename = Lexing.(loc.pos_fname) in
  match Type_lookup.ask_type_info_of id filename position conn with
  | Ok ty -> Some ty
  | Error message -> Log.warn (!%"fail: lookup_type_info '%s' : '%s'" id message);
                     None

let used_by_item (dmod, refs) : Html.elem = (*((dmod, dpath), positions) = *)
  let summary = [Html.text dmod] in
  let children =
    refs
    |> List.concat_map (fun ((_, path), ps) -> List.map (fun pos -> (path, pos)) ps)
    |> List.map (fun (path, pos) ->
           let href = !%"%s.html#ref:%d" dmod pos in
           Html.a ~href [Html.text (!%"%s %d" path pos)])
  in
  Html.details ~summary [Html.ul children]
(*  let href = !%"%s.html#ref:%d" dmod (List.hd positions) in
  Html.a ~href [Html.text (dmod ^ "." ^ dpath)] *)

let make env current_module loc id kind =
  let is_black =
    match env.definition_blacklist with
    | None -> false
    | Some list -> Index_blacklist.is_listed list id
  in
  let type_information =
    match env.type_lookup, kind with
    | Some conn, Glob_kind.Definition when is_black = false ->
       begin match lookup_type_info conn id loc with
       | None -> ""
       | Some (Type_lookup.Markdown md) ->
          !%{|<span class="markdown">%s</span>|} (html_escaped md)
       | Some (PlainText txt) -> !%"<p>%s</p>" (html_escaped txt)
       end |> Option.some
    | _ -> None
  in
  let used_by =
    let defs = Option.bind env.usedby_table
                 (fun tbl -> UsedByTable.find tbl (current_module, id))
    in
    Option.value ~default:[] defs
    |> list_group_by (fun ((dmod, _), _positions) -> dmod)
    |> List.filter (fun (dmod, _) -> dmod <> current_module)
    |> List.map used_by_item
    |> function
      | [] -> None
      | ms -> Some (!%"Used by\n%s" Html.(to_string @@ ul ms))
  in
  let source_url =
    match env.repository_root_url with
    | Some repo_root ->
       let line = loc.Lexing.pos_lnum in
       let filepath =
         String.split_on_char '.' current_module
         |> Directory_mappings.inverse_apply env.directory_mappings
         |> String.concat "/"
       in
       let url = !%"%s/%s.v#L%d"repo_root filepath line in
       Some (!%{|<a href="%s" target="_blank">Source code</a>|} url)
    | None -> None
  in
  [type_information; used_by; source_url]
  |> List.filter_map Fun.id
  |> function
    | [] -> None
    | contents -> Some (String.concat "<hr>" contents)
