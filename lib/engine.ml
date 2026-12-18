open! Core
module Value = Query_eval.Value
open Value

type request =
  { scope : string option
  ; query : string option
  ; directories : string list
  ; emacs : bool
  ; strict : bool
  ; format : Render.format
  ; raw_output : bool
  ; max_results : int option
  }
[@@deriving sexp_of]

type outcome =
  { stdout : string option
  ; stderr : string list
  ; exit_status : int
  }
[@@deriving sexp_of]

let success ?stdout ?(stderr = []) () = { stdout; stderr; exit_status = 0 }
let failure ?(stderr = []) exit_status = { stdout = None; stderr; exit_status }
let target_value target = Value.String (Info_id.Target.to_string target)

let target_option = function
  | None -> Value.Null
  | Some target -> target_value target
;;

let provenance_fields (provenance : Dir_parser.Provenance.t) =
  [ "source_path", Value.String provenance.source_path
  ; "precedence_rank", Int provenance.precedence_rank
  ; "line", Int provenance.line
  ]
;;

let catalog_entry_value (entry : Catalog.Entry.t) =
  Value.Object
    ([ "kind", String "catalog_entry"
     ; "label", String entry.label
     ; "manual", String entry.manual
     ; "node", String entry.node
     ; "description", String entry.description
     ; "category", String entry.category
     ]
     @ provenance_fields entry.provenance)
;;

let catalog_category_value ?(include_entries = true) (category : Catalog.Category.t) =
  Value.Object
    ([ "kind", String "category"
     ; "name", String category.name
     ; ( "entries"
       , List
           (if include_entries
            then List.map category.entries ~f:catalog_entry_value
            else []) )
     ]
     @ provenance_fields category.provenance)
;;

let manual_ref_value (manual : Catalog.Manual_ref.t) =
  Value.Object
    [ "kind", String "manual_ref"
    ; "name", String manual.name
    ; "source_path", String manual.source_path
    ; "precedence_rank", Int manual.precedence_rank
    ]
;;

let node_value manual (node : Manual.Node.t) =
  Value.Object
    [ "kind", String "node"
    ; "manual", String (Info_id.Manual.to_string (Manual.id manual))
    ; "name", String (Info_id.Node.to_string (Manual.Node.name node))
    ; "next", target_option node.header.next
    ; "prev", target_option node.header.prev
    ; "up", target_option node.header.up
    ; "start_byte", Int node.bytes.start
    ; "end_byte", Int node.bytes.end_
    ; "start_line", Int node.lines.start
    ; "end_line", Int node.lines.end_
    ; "source_path", String node.source_path
    ]
;;

let menu_value (entry : Manual.Menu_entry.t) =
  Value.Object
    [ "kind", String "menu_entry"
    ; "label", String entry.label
    ; "target", target_value entry.target
    ; "description", String entry.description
    ; "start_line", Int entry.lines.start
    ; "end_line", Int entry.lines.end_
    ]
;;

let xref_value (xref : Manual.Xref.t) =
  Value.Object
    [ "kind", String "xref"
    ; "label", String xref.label
    ; "target", target_value xref.target
    ; "start_line", Int xref.lines.start
    ; "end_line", Int xref.lines.end_
    ]
;;

let index_value (entry : Manual.Index_entry.t) =
  Value.Object
    [ "kind", String "index_entry"
    ; "term", String entry.term
    ; "target", target_value entry.target
    ; "description", String entry.description
    ; "start_line", Int entry.lines.start
    ; "end_line", Int entry.lines.end_
    ]
;;

let anchor_value (anchor : Manual.Anchor.t) =
  Value.Object
    [ "kind", String "anchor"
    ; "name", String anchor.name
    ; "byte", Int anchor.bytes.start
    ; "line", Int anchor.line
    ]
;;

let search_value (match_ : Search.Match.t) =
  Value.Object
    [ "kind", String "search_match"
    ; "manual", String (Info_id.Manual.to_string match_.manual)
    ; "node", String (Info_id.Node.to_string match_.node)
    ; "source_path", String match_.source_path
    ; "byte", Int match_.byte
    ; "line", Int match_.line
    ; "column", Int match_.column
    ; "match", String match_.matched
    ; "snippet", String match_.snippet
    ]
;;

let tree_value manual trees =
  let rec value (tree : Graph.Tree.t) =
    match node_value manual tree.node with
    | Value.Object fields ->
      Value.Object
        (fields
         @ [ "cycle", Bool tree.cycle
           ; "children", List (List.map tree.children ~f:value)
           ])
    | _ -> assert false
  in
  Value.List (List.map trees ~f:value)
;;

let render_error ~code ~exit_class ?source ?line ~hint message =
  Diagnostic.create ~code ~severity:Error ~exit_class ~message ?source ?line ~hint ()
  |> Diagnostic.render
;;

let query_error ~code ~hint message =
  Error (render_error ~code ~exit_class:Usage ~hint message)
;;

let parse_single_string_argument name = function
  | [ Value.String value ] -> Ok value
  | _ ->
    query_error
      ~code:Query_argument
      ~hint:(sprintf "pass one quoted string argument, for example .%s(\"value\")" name)
      (sprintf ".%s expects one string argument" name)
;;

let parse_optional_depth name = function
  | [] -> Ok None
  | [ Value.Int value ] when value >= 0 -> Ok (Some value)
  | _ ->
    query_error
      ~code:Query_argument
      ~hint:"omit the depth argument or pass a non-negative integer, for example .tree(2)"
      (sprintf ".%s expects an optional non-negative integer" name)
;;

let current_kind = function
  | Value.Object fields ->
    (match List.Assoc.find fields ~equal:String.equal "kind" with
     | Some (Value.String kind) -> Some kind
     | _ -> None)
  | _ -> None
;;

let is_root_kind expected current =
  Option.equal String.equal (current_kind current) (Some expected)
;;

let current_node_name = function
  | Value.Object fields ->
    (match List.Assoc.find fields ~equal:String.equal "name" with
     | Some (Value.String name) -> Some name
     | _ -> None)
  | _ -> None
;;

let nodes_for_current manual current =
  match current with
  | Value.List values ->
    List.map values ~f:current_node_name
    |> Option.all
    |> Option.bind ~f:(fun names ->
      List.map names ~f:(fun name ->
        Info_id.Node.of_string name |> Or_error.bind ~f:(Manual.node_by_name manual))
      |> Or_error.all
      |> Or_error.ok)
  | _ ->
    (match current_kind current, current_node_name current with
     | Some "node", Some name ->
       Info_id.Node.of_string name
       |> Or_error.bind ~f:(Manual.node_by_name manual)
       |> Or_error.ok
       |> Option.map ~f:List.return
     | _ -> None)
;;

let selected_nodes manual current =
  match nodes_for_current manual current with
  | Some nodes -> Ok nodes
  | None when is_root_kind "manual" current -> Ok (Manual.nodes manual)
  | None ->
    query_error
      ~code:Query_scope
      ~hint:"start from .nodes or select one node with .node(\"Name\")"
      "selector requires a manual, node, or node collection"
;;

let edit_distance left right =
  let m = String.length left in
  let n = String.length right in
  if m = 0
  then n
  else if n = 0
  then m
  else (
    let prev = Array.init (n + 1) ~f:Fn.id in
    let curr = Array.create ~len:(n + 1) 0 in
    for i = 1 to m do
      curr.(0) <- i;
      for j = 1 to n do
        let cost = if Char.equal left.[i - 1] right.[j - 1] then 0 else 1 in
        curr.(j)
        <- Int.min (Int.min (prev.(j) + 1) (curr.(j - 1) + 1)) (prev.(j - 1) + cost)
      done;
      Array.blit ~src:curr ~src_pos:0 ~dst:prev ~dst_pos:0 ~len:(n + 1)
    done;
    prev.(n))
;;

let closest_node_suggestions manual requested =
  let requested_lc = String.lowercase (String.strip requested) in
  if String.is_empty requested_lc
  then []
  else (
    let max_distance = Int.max 2 (String.length requested_lc / 2) in
    Manual.nodes manual
    |> List.filter_map ~f:(fun node ->
      let candidate = Info_id.Node.to_string (Manual.Node.name node) in
      let candidate_lc = String.lowercase candidate in
      let exact_ci = String.equal requested_lc candidate_lc in
      let substring_match =
        String.length requested_lc >= 2
        && (String.is_substring candidate_lc ~substring:requested_lc
            || String.is_substring requested_lc ~substring:candidate_lc)
      in
      let distance =
        if
          Int.abs (String.length requested_lc - String.length candidate_lc) > max_distance
          && not substring_match
        then max_distance + 1
        else edit_distance requested_lc candidate_lc
      in
      if exact_ci || substring_match || distance <= max_distance
      then Some ((not exact_ci, not substring_match, distance, candidate), candidate)
      else None)
    |> List.sort ~compare:(fun (left, _) (right, _) ->
      [%compare: bool * bool * int * string] left right)
    |> List.map ~f:snd
    |> List.stable_dedup ~compare:String.compare
    |> fun names -> List.take names 3)
;;

let node_not_found_hint manual node_name =
  match closest_node_suggestions manual node_name with
  | [] -> sprintf "run .search(%S) or .nodes | map(.name)" node_name
  | suggestions ->
    let quoted = List.map suggestions ~f:(sprintf "%S") |> String.concat ~sep:", " in
    sprintf "did you mean %s? Or run .search(%S) or .nodes | map(.name)" quoted node_name
;;

let manual_selector manual ~current ~name ~args =
  let require_manual_root f =
    if is_root_kind "manual" current
    then f ()
    else
      query_error
        ~code:Query_scope
        ~hint:
          (sprintf
             "start a new query at .%s or access a field on the current object"
             name)
        (sprintf ".%s is a manual root selector" name)
  in
  let all_nodes () = Manual.nodes manual in
  match Query_typecheck.Selector.find_in_scope ~scope:Manual name with
  | None ->
    query_error
      ~code:Query_selector
      ~hint:
        (sprintf
           "valid manual selectors: %s"
           (Query_typecheck.Selector.names_for_scope Manual
            |> List.map ~f:(( ^ ) ".")
            |> String.concat ~sep:", "))
      (sprintf "unknown manual selector .%s" name)
  | Some spec ->
    (match spec.selector with
     | Summary ->
       require_manual_root (fun () ->
         Ok
           (Value.Object
              [ "kind", String "manual_summary"
              ; "manual", String (Info_id.Manual.to_string (Manual.id manual))
              ; "source_path", String (Manual.source manual).main_path
              ; "nodes", Int (List.length (Manual.nodes manual))
              ; "diagnostics", Int (List.length (Manual.diagnostics manual))
              ]))
     | Nodes ->
       require_manual_root (fun () ->
         Ok (List (List.map (all_nodes ()) ~f:(node_value manual))))
     | Node ->
       require_manual_root (fun () ->
         Result.bind (parse_single_string_argument name args) ~f:(fun node_name ->
           Info_id.Node.of_string node_name
           |> Or_error.bind ~f:(Manual.node_by_name manual)
           |> Result.map_error ~f:(fun error ->
             render_error
               ~code:Node_not_found
               ~exit_class:Usage
               ~hint:(node_not_found_hint manual node_name)
               (Error.to_string_hum error))
           |> Result.map ~f:(node_value manual)))
     | Tree ->
       require_manual_root (fun () ->
         Result.map (parse_optional_depth name args) ~f:(fun max_depth ->
           Graph.create manual |> Graph.tree ?max_depth |> tree_value manual))
     | Menus ->
       Result.map (selected_nodes manual current) ~f:(fun nodes ->
         Value.List
           (nodes |> List.concat_map ~f:(fun node -> node.menus) |> List.map ~f:menu_value))
     | Xrefs ->
       Result.map (selected_nodes manual current) ~f:(fun nodes ->
         Value.List
           (nodes |> List.concat_map ~f:(fun node -> node.xrefs) |> List.map ~f:xref_value))
     | Indices ->
       Result.map (selected_nodes manual current) ~f:(fun nodes ->
         Value.List
           (nodes
            |> List.concat_map ~f:(fun node -> node.indices)
            |> List.map ~f:index_value))
     | Anchors ->
       Result.map (selected_nodes manual current) ~f:(fun nodes ->
         Value.List
           (nodes
            |> List.concat_map ~f:(fun node -> node.anchors)
            |> List.map ~f:anchor_value))
     | Text ->
       (match nodes_for_current manual current with
        | Some [ node ] -> Ok (Value.String node.body)
        | Some nodes ->
          Ok (Value.List (List.map nodes ~f:(fun node -> Value.String node.body)))
        | None ->
          query_error
            ~code:Query_scope
            ~hint:"use .node(\"Name\") | .text"
            ".text requires a node or node collection")
     | Search ->
       require_manual_root (fun () ->
         Result.bind (parse_single_string_argument name args) ~f:(fun pattern ->
           Result.bind
             (Search.Pattern.of_query_string pattern
              |> Result.map_error ~f:(fun message ->
                render_error
                  ~code:Search_pattern
                  ~exit_class:Usage
                  ~hint:
                    "use /pattern/ or /pattern/i for RE2 regex search, or omit slashes \
                     for literal containment"
                  message))
             ~f:(fun pattern ->
               Search.manual manual pattern
               |> Result.map_error ~f:(fun error ->
                 render_error
                   ~code:Search_pattern
                   ~exit_class:Usage
                   ~hint:
                     "fix the RE2 regular expression syntax or remove /.../ for a \
                      literal search"
                   (Search.error_message error))
               |> Result.map ~f:(fun matches ->
                 Value.List (List.map matches ~f:search_value)))))
     | Categories | Entries | Manuals -> assert false)
;;

let compression_error_code = function
  | Compression.Limit_exceeded _ -> Diagnostic.Code.Limit_exceeded
  | Io_error _ | Malformed_compression _ -> Diagnostic.Code.Io_error
;;

let source_error_classification = function
  | Source.Not_found _ | Invalid_manual_path _ ->
    Diagnostic.Code.Manual_resolve, Diagnostic.Exit_class.Resolution
  | Compression_error error ->
    compression_error_code error, Diagnostic.Exit_class.Resolution
  | Too_many_indirect_parts _ ->
    Diagnostic.Code.Limit_exceeded, Diagnostic.Exit_class.Resolution
  | Invalid_indirect_entry _ -> Diagnostic.Code.Info_parse, Diagnostic.Exit_class.Parse
;;

let source_error_hint = function
  | Source.Not_found _ ->
    "Check INFOPATH, pass the containing directory with --directory, or prefix local \
     files with ./ or ../."
  | Invalid_manual_path _ ->
    "Use a relative Info manual identifier without '..', or pass an explicit path \
     starting with /, ./, or ../ as the CLI scope."
  | Compression_error (Io_error _) -> "Verify the file exists and is readable."
  | Compression_error (Malformed_compression _) ->
    "Verify the file is a valid gzip archive or decompress it."
  | Compression_error (Limit_exceeded _) ->
    "Verify the file is within the bounded loader size limit."
  | Too_many_indirect_parts _ ->
    "Regenerate the manual with fewer split parts or raise the bounded loader policy in \
     code."
  | Invalid_indirect_entry _ ->
    "Regenerate the Info manual or repair its Indirect table so all part paths stay \
     inside the manual directory."
;;

let load_catalog info_path =
  let discovery = Info_path.discover_dir_files info_path in
  let parsed, load_diagnostics =
    List.fold
      discovery.files
      ~init:([], [])
      ~f:(fun (parsed, diagnostics) (entry, path) ->
        match Compression.read_file path with
        | Ok contents ->
          ( Dir_parser.parse_string
              ~source_path:path
              ~precedence_rank:entry.precedence_rank
              contents
            :: parsed
          , diagnostics )
        | Error error ->
          let diagnostic =
            Diagnostic.create
              ~code:(compression_error_code error)
              ~severity:Warning
              ~exit_class:Resolution
              ~source:path
              ~message:(Source.error_message (Source.Compression_error error))
              ~hint:(source_error_hint (Source.Compression_error error))
              ()
          in
          parsed, diagnostic :: diagnostics)
  in
  let catalog = Catalog.merge (List.rev parsed) in
  { catalog with
    diagnostics = discovery.diagnostics @ List.rev load_diagnostics @ catalog.diagnostics
  }
;;

let search_coverage_warning ~exit_class ?source message =
  Diagnostic.create
    ~code:Search_coverage
    ~severity:Warning
    ~exit_class
    ?source
    ~message
    ~hint:"inspect the named manual or rerun with --strict to require full coverage."
    ()
;;

let global_search ~directories catalog pattern =
  let seen_paths = String.Hash_set.create () in
  let seen_names = String.Hash_set.create () in
  List.fold
    catalog.Catalog.manuals
    ~init:([], [])
    ~f:(fun (matches, warnings) manual_ref ->
      if Hash_set.mem seen_names manual_ref.name
      then matches, warnings
      else (
        Hash_set.add seen_names manual_ref.name;
        match Source.resolve_info_path ~directories manual_ref.name with
        | Error error ->
          let _, exit_class = source_error_classification error in
          ( matches
          , search_coverage_warning
              ~exit_class
              ~source:manual_ref.source_path
              (Source.error_message error)
            :: warnings )
        | Ok resolved_path ->
          let canonical = Source.canonical_path resolved_path in
          if Hash_set.mem seen_paths canonical
          then matches, warnings
          else (
            Hash_set.add seen_paths canonical;
            match Source.load_resolved_path resolved_path with
            | Error error ->
              let _, exit_class = source_error_classification error in
              ( matches
              , search_coverage_warning
                  ~exit_class
                  ~source:resolved_path
                  (Source.error_message error)
                :: warnings )
            | Ok source ->
              (match Info_parser.parse source with
               | Error error ->
                 ( matches
                 , search_coverage_warning
                     ~exit_class:Parse
                     ~source:resolved_path
                     (Sexp.to_string_hum ([%sexp_of: Info_parser.error] error))
                   :: warnings )
               | Ok manual ->
                 let warnings =
                   List.rev_append
                     (List.map (Manual.diagnostics manual) ~f:(fun diagnostic ->
                        search_coverage_warning
                          ~exit_class:Parse
                          ~source:resolved_path
                          (Sexp.to_string_hum
                             ([%sexp_of: Manual.Diagnostic.t] diagnostic))))
                     warnings
                 in
                 (match Search.manual manual pattern with
                  | Error error ->
                    ( matches
                    , search_coverage_warning
                        ~exit_class:Usage
                        ~source:resolved_path
                        (Search.error_message error)
                      :: warnings )
                  | Ok found ->
                    let ranked =
                      List.map found ~f:(fun match_ -> manual_ref.precedence_rank, match_)
                    in
                    List.rev_append ranked matches, warnings)))))
  |> Tuple2.map_fst ~f:(fun ranked_matches ->
    List.rev ranked_matches
    |> List.sort ~compare:(fun (left_rank, (left : Search.Match.t)) (right_rank, right) ->
      let key rank (match_ : Search.Match.t) =
        let exact_manual = Info_id.Manual.to_string match_.manual in
        let normalized_manual = String.lowercase exact_manual in
        rank, normalized_manual, exact_manual, match_.byte, match_.line, match_.column
      in
      [%compare: int * string * string * int * int * int]
        (key left_rank left)
        (key right_rank right))
    |> List.map ~f:snd)
  |> Tuple2.map_snd ~f:List.rev
;;

let catalog_selector ~directories ~search_warnings catalog ~current ~name ~args =
  let require_catalog_root f =
    if is_root_kind "catalog" current
    then f ()
    else
      query_error
        ~code:Query_scope
        ~hint:
          (sprintf
             "start a new query at .%s or access a field on the current object"
             name)
        (sprintf ".%s is a catalog root selector" name)
  in
  match Query_typecheck.Selector.find_in_scope ~scope:Catalog name with
  | None ->
    query_error
      ~code:Query_selector
      ~hint:
        (sprintf
           "valid catalog selectors: %s"
           (Query_typecheck.Selector.names_for_scope Catalog
            |> List.map ~f:(( ^ ) ".")
            |> String.concat ~sep:", "))
      (sprintf "unknown catalog selector .%s" name)
  | Some spec ->
    (match spec.selector with
     | Summary ->
       require_catalog_root (fun () ->
         Ok
           (Value.Object
              [ "kind", String "catalog_summary"
              ; "sources", Int (List.length catalog.Catalog.sources)
              ; "categories", Int (List.length catalog.categories)
              ; "entries", Int (List.length catalog.entries)
              ; "manuals", Int (List.length catalog.manuals)
              ; "diagnostics", Int (List.length catalog.diagnostics)
              ]))
     | Categories ->
       require_catalog_root (fun () ->
         Ok (List (List.map catalog.categories ~f:catalog_category_value)))
     | Entries ->
       require_catalog_root (fun () ->
         Ok (List (List.map catalog.entries ~f:catalog_entry_value)))
     | Manuals ->
       require_catalog_root (fun () ->
         Ok (List (List.map catalog.manuals ~f:manual_ref_value)))
     | Tree ->
       require_catalog_root (fun () ->
         Result.map (parse_optional_depth name args) ~f:(fun depth ->
           let include_entries =
             Option.value_map depth ~default:true ~f:(fun depth -> depth > 0)
           in
           Value.List
             (List.map catalog.categories ~f:(catalog_category_value ~include_entries))))
     | Search ->
       require_catalog_root (fun () ->
         Result.bind (parse_single_string_argument name args) ~f:(fun query ->
           Result.bind
             (Search.Pattern.of_query_string query
              |> Result.map_error ~f:(fun message ->
                render_error
                  ~code:Search_pattern
                  ~exit_class:Usage
                  ~hint:
                    "use /pattern/ or /pattern/i for RE2 regex search, or omit slashes \
                     for literal containment"
                  message))
             ~f:(fun pattern ->
               Result.bind
                 (Search.validate pattern
                  |> Result.map_error ~f:(fun error ->
                    render_error
                      ~code:Search_pattern
                      ~exit_class:Usage
                      ~hint:
                        "fix the RE2 regular expression syntax or remove /.../ for a \
                         literal search"
                      (Search.error_message error)))
                 ~f:(fun () ->
                   let matches, warnings = global_search ~directories catalog pattern in
                   search_warnings := warnings;
                   Ok (Value.List (List.map matches ~f:search_value))))))
     | Nodes | Node | Menus | Xrefs | Indices | Anchors | Text -> assert false)
;;

let parse_query ~scope query =
  Query_parser.parse query
  |> Result.map_error ~f:Query_parser.render_error
  |> Result.bind ~f:(fun query ->
    Result.map (Query_typecheck.check ~scope query) ~f:(fun () -> query))
;;

let evaluate ~scope ~selector ~initial query =
  match query with
  | None -> Ok initial
  | Some query ->
    Result.bind (parse_query ~scope query) ~f:(Query_eval.run ~selector ~initial)
;;

let preview_limit ~max_results =
  Option.value_map max_results ~default:Int.max_value ~f:(Int.min 20)
;;

let catalog_initial ~max_results catalog =
  let limit = preview_limit ~max_results in
  let visible_categories = List.take catalog.Catalog.categories limit in
  let category_summaries =
    List.map visible_categories ~f:(fun category ->
      Value.Object
        [ "kind", String "category_summary"
        ; "name", String category.name
        ; "entries", Int (List.length category.entries)
        ])
  in
  let visible_entries = List.take catalog.entries limit in
  Value.Object
    [ "kind", String "catalog"
    ; ( "summary"
      , Object
          [ "sources", Int (List.length catalog.Catalog.sources)
          ; "categories", Int (List.length catalog.categories)
          ; "entries", Int (List.length catalog.entries)
          ; "manuals", Int (List.length catalog.manuals)
          ] )
    ; "categories", List category_summaries
    ; "categories_returned", Int (List.length visible_categories)
    ; "categories_truncated", Bool (List.length catalog.categories > limit)
    ; "entries", List (List.map visible_entries ~f:catalog_entry_value)
    ; "entries_returned", Int (List.length visible_entries)
    ; "entries_truncated", Bool (List.length catalog.entries > limit)
    ]
;;

let rec count_tree_nodes (tree : Graph.Tree.t) =
  1 + List.sum (module Int) tree.children ~f:count_tree_nodes
;;

let limit_trees ~max_nodes trees =
  let remaining = ref (Int.max 0 max_nodes) in
  let returned = ref 0 in
  let truncated = ref false in
  let rec visit_list trees =
    List.fold trees ~init:[] ~f:(fun acc (tree : Graph.Tree.t) ->
      if !remaining > 0
      then (
        Int.decr remaining;
        Int.incr returned;
        let children = visit_list tree.children in
        { tree with children } :: acc)
      else (
        truncated := true;
        acc))
    |> List.rev
  in
  let total = List.sum (module Int) trees ~f:count_tree_nodes in
  let visible = visit_list trees in
  visible, !returned, !truncated || total > !returned
;;

let manual_initial ~max_results manual =
  let limit = preview_limit ~max_results in
  let graph = Graph.create manual in
  let trees, tree_returned, tree_truncated =
    Graph.tree ~max_depth:1 graph |> limit_trees ~max_nodes:limit
  in
  let all_menus =
    Manual.top manual |> Option.value_map ~default:[] ~f:(fun node -> node.menus)
  in
  let visible_menus = List.take all_menus limit in
  Value.Object
    [ "kind", String "manual"
    ; ( "summary"
      , Object
          [ "manual", String (Info_id.Manual.to_string (Manual.id manual))
          ; "source_path", String (Manual.source manual).main_path
          ; "nodes", Int (List.length (Manual.nodes manual))
          ] )
    ; "tree", tree_value manual trees
    ; "tree_returned", Int tree_returned
    ; "tree_truncated", Bool tree_truncated
    ; "menu", List (List.map visible_menus ~f:menu_value)
    ; "menu_returned", Int (List.length visible_menus)
    ; "menu_truncated", Bool (List.length all_menus > limit)
    ]
;;

let diagnostic_lines diagnostics = List.map diagnostics ~f:Diagnostic.render

let strict_status diagnostics =
  List.map diagnostics ~f:(fun diagnostic ->
    Diagnostic.Exit_class.status (Diagnostic.exit_class diagnostic))
  |> List.max_elt ~compare:Int.compare
;;

let manual_diagnostic_lines manual =
  List.map (Manual.diagnostics manual) ~f:(fun diagnostic ->
    Diagnostic.create
      ~code:Info_parse_warning
      ~severity:Warning
      ~exit_class:Parse
      ~message:(Sexp.to_string_hum ([%sexp_of: Manual.Diagnostic.t] diagnostic))
      ~hint:"regenerate the manual with makeinfo; use --strict to reject recovered input."
      ()
    |> Diagnostic.render)
;;

let execute_with_info_path request info_path =
  let directories = Info_path.directories info_path in
  let render value =
    Render.render
      ~format:request.format
      ~raw_output:request.raw_output
      ~max_results:request.max_results
      value
  in
  match request.scope with
  | None | Some "dir" | Some "(dir)Top" | Some "(dir)top" ->
    let catalog = load_catalog info_path in
    let stderr = diagnostic_lines catalog.Catalog.diagnostics in
    let catalog_strict = strict_status catalog.diagnostics in
    if List.is_empty catalog.sources && List.is_empty catalog.entries
    then
      failure
        ~stderr:
          (stderr
           @ [ render_error
                 ~code:Catalog_empty
                 ~exit_class:Resolution
                 ~hint:"set INFOPATH or pass an Info directory with --directory."
                 "no readable Info directory files"
             ])
        2
    else if request.strict && Option.is_some catalog_strict
    then failure ~stderr (Option.value_exn catalog_strict)
    else (
      let initial = catalog_initial ~max_results:request.max_results catalog in
      let search_warnings = ref [] in
      match
        evaluate
          ~scope:Query_typecheck.Catalog
          ~selector:(catalog_selector ~directories ~search_warnings catalog)
          ~initial
          request.query
      with
      | Ok value ->
        let warning_lines = diagnostic_lines !search_warnings in
        let stderr = stderr @ warning_lines in
        (match request.strict, strict_status !search_warnings with
         | true, Some status -> failure ~stderr status
         | _ -> success ~stdout:(render value) ~stderr ())
      | Error error -> failure ~stderr:(stderr @ [ error ]) 1)
  | Some scope ->
    (match Source.load ~allow_explicit_path:true ~directories scope with
     | Error error ->
       let code, exit_class = source_error_classification error in
       failure
         ~stderr:
           [ render_error
               ~code
               ~exit_class
               ~hint:(source_error_hint error)
               (Source.error_message error)
           ]
         (Diagnostic.Exit_class.status exit_class)
     | Ok source ->
       (match Info_parser.parse source with
        | Error error ->
          failure
            ~stderr:
              [ render_error
                  ~code:Info_parse
                  ~exit_class:Parse
                  ~hint:"regenerate the Info manual and inspect its node separators."
                  (Sexp.to_string_hum ([%sexp_of: Info_parser.error] error))
              ]
            3
        | Ok manual ->
          let stderr = manual_diagnostic_lines manual in
          if request.strict && not (List.is_empty stderr)
          then failure ~stderr 3
          else (
            let initial = manual_initial ~max_results:request.max_results manual in
            match
              evaluate
                ~scope:Query_typecheck.Manual
                ~selector:(manual_selector manual)
                ~initial
                request.query
            with
            | Ok value -> success ~stdout:(render value) ~stderr ()
            | Error error -> failure ~stderr:(stderr @ [ error ]) 1)))
;;

let execute request =
  let environment = Stdlib.Sys.getenv_opt "INFOPATH" in
  let emacs_directories = if request.emacs then Emacs_info.directories () else Ok [] in
  match emacs_directories with
  | Error error ->
    failure
      ~stderr:
        [ render_error
            ~code:Emacs_info
            ~exit_class:Resolution
            ~hint:
              "start an Emacs server, verify emacsclient can connect, or omit --emacs \
               and pass directories with --directory."
            (Sexp.to_string_hum ([%sexp_of: Emacs_info.error] error))
        ]
      2
  | Ok emacs_directories ->
    Info_path.effective
      ~explicit:(request.directories @ emacs_directories)
      ~environment
      ()
    |> execute_with_info_path request
;;
