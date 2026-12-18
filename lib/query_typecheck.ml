open! Core

type scope =
  | Catalog
  | Manual
[@@deriving sexp_of, compare, equal]

module Selector = struct
  type arity =
    | Zero
    | One_string
    | Optional_non_negative_int
  [@@deriving compare, equal, sexp_of]

  type t =
    | Summary
    | Tree
    | Categories
    | Entries
    | Manuals
    | Nodes
    | Node
    | Search
    | Menus
    | Xrefs
    | Indices
    | Anchors
    | Text
  [@@deriving compare, equal, sexp_of]

  type spec =
    { selector : t
    ; name : string
    ; scopes : scope list
    ; arity : arity
    }
  [@@deriving compare, equal, sexp_of]

  let all =
    [ { selector = Summary; name = "summary"; scopes = [ Catalog; Manual ]; arity = Zero }
    ; { selector = Tree
      ; name = "tree"
      ; scopes = [ Catalog; Manual ]
      ; arity = Optional_non_negative_int
      }
    ; { selector = Categories; name = "categories"; scopes = [ Catalog ]; arity = Zero }
    ; { selector = Entries; name = "entries"; scopes = [ Catalog ]; arity = Zero }
    ; { selector = Manuals; name = "manuals"; scopes = [ Catalog ]; arity = Zero }
    ; { selector = Nodes; name = "nodes"; scopes = [ Manual ]; arity = Zero }
    ; { selector = Node; name = "node"; scopes = [ Manual ]; arity = One_string }
    ; { selector = Search
      ; name = "search"
      ; scopes = [ Catalog; Manual ]
      ; arity = One_string
      }
    ; { selector = Menus; name = "menus"; scopes = [ Manual ]; arity = Zero }
    ; { selector = Xrefs; name = "xrefs"; scopes = [ Manual ]; arity = Zero }
    ; { selector = Indices; name = "indices"; scopes = [ Manual ]; arity = Zero }
    ; { selector = Anchors; name = "anchors"; scopes = [ Manual ]; arity = Zero }
    ; { selector = Text; name = "text"; scopes = [ Manual ]; arity = Zero }
    ]
  ;;

  let find name = List.find all ~f:(fun spec -> String.equal spec.name name)

  let find_in_scope ~scope name =
    match find name with
    | Some spec when List.mem spec.scopes scope ~equal:equal_scope -> Some spec
    | _ -> None
  ;;

  let names_for_scope scope =
    List.filter_map all ~f:(fun spec ->
      if List.mem spec.scopes scope ~equal:equal_scope then Some spec.name else None)
  ;;
end

type value_type =
  | Catalog_root
  | Manual_root
  | Node
  | Node_list
  | List_value
  | Object
  | String_scalar
  | Scalar
  | Unknown
[@@deriving sexp_of]

let value_type_name = function
  | String_scalar -> "string"
  | value_type ->
    Sexp.to_string_hum ([%sexp_of: value_type] value_type) |> String.lowercase
;;

let scope_name = function
  | Catalog -> "catalog"
  | Manual -> "manual"
;;

let scope_selector_list scope =
  Selector.names_for_scope scope |> List.map ~f:(( ^ ) ".") |> String.concat ~sep:", "
;;

let error ~hint message =
  Diagnostic.create
    ~code:Query_typecheck
    ~severity:Error
    ~exit_class:Usage
    ~message
    ~hint
    ()
  |> Diagnostic.render
  |> Result.fail
;;

let stage_error ~stage ~current message hint =
  error
    ~hint
    (sprintf "stage %d has current type %s: %s" stage (value_type_name current) message)
;;

let rec check_expr = function
  | Query_ast.Literal _ | Field _ -> Ok ()
  | Call (name, arguments) ->
    if not (List.mem [ "contains"; "startswith"; "endswith" ] name ~equal:String.equal)
    then
      error
        ~hint:"supported expression functions are contains, startswith, and endswith"
        (sprintf "unknown expression function %S" name)
    else if not (Int.equal (List.length arguments) 2)
    then
      error
        ~hint:(sprintf "pass two string expressions to %s(value, pattern)" name)
        (sprintf "%s expects exactly two arguments" name)
    else List.map arguments ~f:check_expr |> Result.all_unit
  | Compare (_, left, right) | And (left, right) | Or (left, right) ->
    Result.all_unit [ check_expr left; check_expr right ]
;;

let is_string_literal = function
  | Query_ast.Literal (String _) -> true
  | _ -> false
;;

let is_non_negative_int_literal = function
  | Query_ast.Literal (Int value) -> value >= 0
  | _ -> false
;;

let check_arity (spec : Selector.spec) args =
  match spec.arity, args with
  | Zero, [] -> Ok ()
  | Zero, _ ->
    error
      ~hint:(sprintf "remove arguments from .%s" spec.name)
      (sprintf ".%s does not accept arguments" spec.name)
  | One_string, [ argument ] when is_string_literal argument -> Ok ()
  | One_string, _ ->
    error
      ~hint:
        (sprintf "pass one quoted string literal, for example .%s(\"value\")" spec.name)
      (sprintf ".%s expects one string literal" spec.name)
  | Optional_non_negative_int, [] -> Ok ()
  | Optional_non_negative_int, [ argument ] when is_non_negative_int_literal argument ->
    Ok ()
  | Optional_non_negative_int, _ ->
    error
      ~hint:"omit the depth argument or pass a non-negative integer, for example .tree(2)"
      (sprintf ".%s expects an optional non-negative integer" spec.name)
;;

let list_like = function
  | Node_list | List_value | Unknown -> true
  | _ -> false
;;

let apply_postfix_type value_type = function
  | Query_ast.Index _ ->
    (match value_type with
     | Node_list -> Ok Node
     | List_value | Unknown -> Ok Unknown
     | _ ->
       error
         ~hint:"apply [index] after a collection selector such as .nodes"
         "indexing requires a collection")
  | Slice _ ->
    (match value_type with
     | Node_list -> Ok Node_list
     | List_value -> Ok List_value
     | Unknown -> Ok Unknown
     | _ ->
       error
         ~hint:"apply [start:end] after a collection selector such as .nodes"
         "slicing requires a collection")
  | Field_access _ ->
    (match value_type with
     | Scalar | String_scalar ->
       error
         ~hint:"remove the field access on a scalar value"
         "field access requires an object"
     | List_value | Node_list ->
       error
         ~hint:"use map(.field) or index an element with [0] before field access"
         "field access requires an object"
     | Catalog_root | Manual_root | Node | Object | Unknown -> Ok Unknown)
;;

let infer_select ~scope ~stage ~current ~name ~args =
  let open Result.Let_syntax in
  match name with
  | "length" ->
    if not (List.is_empty args)
    then error ~hint:"remove arguments from .length" ".length does not accept arguments"
    else (
      match current with
      | Node_list | List_value | String_scalar | Unknown -> Ok Scalar
      | Catalog_root ->
        stage_error
          ~stage
          ~current
          ".length requires a collection or string"
          "select a collection first, for example .manuals | .length or .entries | \
           .length"
      | Manual_root ->
        stage_error
          ~stage
          ~current
          ".length requires a collection or string"
          "select a collection first, for example .nodes | .length"
      | Node ->
        stage_error
          ~stage
          ~current
          ".length requires a collection or string"
          "select a collection or text first, for example .menus | .length or .text | \
           .length"
      | Object | Scalar ->
        stage_error
          ~stage
          ~current
          ".length requires a collection or string"
          "apply .length to a collection or string value")
  | _ ->
    (match current with
     | Catalog_root | Manual_root ->
       (match Selector.find name with
        | Some spec when List.mem spec.scopes scope ~equal:equal_scope ->
          let%bind () = check_arity spec args in
          (match spec.selector with
           | Summary -> Ok Object
           | Tree | Categories | Entries | Manuals | Search -> Ok List_value
           | Nodes -> Ok Node_list
           | Node -> Ok Node
           | Menus | Xrefs | Indices | Anchors -> Ok List_value
           | Text ->
             stage_error
               ~stage
               ~current
               ".text requires a node or node collection"
               "use .node(\"Name\") | .text")
        | Some _ ->
          let hint =
            match scope with
            | Catalog ->
              sprintf
                "use a catalog selector (%s) or pass a manual scope, e.g. texiq MANUAL \
                 '.%s'"
                (scope_selector_list Catalog)
                name
            | Manual ->
              sprintf
                "use a manual selector (%s) or query the catalog with texiq dir '.%s'"
                (scope_selector_list Manual)
                name
          in
          stage_error
            ~stage
            ~current
            (sprintf ".%s is not available in %s scope" name (scope_name scope))
            hint
        | None ->
          stage_error
            ~stage
            ~current
            (sprintf "unknown %s selector .%s" (scope_name scope) name)
            (sprintf
               "valid %s selectors: %s"
               (scope_name scope)
               (scope_selector_list scope)))
     | Node | Node_list | List_value | Object | String_scalar | Scalar | Unknown ->
       (match name with
        | ("menus" | "xrefs" | "indices" | "anchors")
          when equal_scope scope Manual
               || Poly.equal current Node
               || Poly.equal current Node_list ->
          let spec = Selector.find name |> Option.value_exn in
          let%bind () = check_arity spec args in
          (match current with
           | Node | Node_list -> Ok List_value
           | Object | Unknown -> Ok Unknown
           | _ ->
             stage_error
               ~stage
               ~current
               (sprintf ".%s requires a manual, node, or node collection" name)
               "use .node(\"Name\") or .nodes before this selector")
        | "text" ->
          let spec = Selector.find "text" |> Option.value_exn in
          let%bind () = check_arity spec args in
          (match current with
           | Node -> Ok String_scalar
           | Node_list -> Ok List_value
           | Object | Unknown -> Ok Unknown
           | _ ->
             stage_error
               ~stage
               ~current
               ".text requires a node or node collection"
               "use .node(\"Name\") | .text")
        | _ ->
          if not (List.is_empty args)
          then (
            match Selector.find name with
            | Some _ ->
              stage_error
                ~stage
                ~current
                (sprintf ".%s is a root selector" name)
                "start a new query at this selector"
            | None ->
              stage_error
                ~stage
                ~current
                (sprintf "unknown selector .%s" name)
                "field access does not accept arguments")
          else (
            match current with
            | Object | Unknown | Node -> Ok Unknown
            | List_value | Node_list ->
              (match Selector.find name with
               | Some _ ->
                 stage_error
                   ~stage
                   ~current
                   (sprintf ".%s is a root selector" name)
                   (sprintf
                      "start a new query at .%s, index an item with [0], or use map(.%s)"
                      name
                      name)
               | None ->
                 stage_error
                   ~stage
                   ~current
                   (sprintf "field .%s requires an object" name)
                   (sprintf "use map(.%s) or index an element with [0]" name))
            | Scalar | String_scalar ->
              stage_error
                ~stage
                ~current
                (sprintf ".%s requires an object" name)
                "remove the field stage"
            | Catalog_root | Manual_root -> assert false)))
;;

let check ~scope query =
  let initial =
    match scope with
    | Catalog -> Catalog_root
    | Manual -> Manual_root
  in
  List.foldi query ~init:(Ok initial) ~f:(fun index current stage ->
    let stage_number = index + 1 in
    Result.bind current ~f:(fun current ->
      match stage with
      | Query_ast.Select { name; args; postfixes } ->
        Result.bind
          (List.map args ~f:check_expr |> Result.all_unit)
          ~f:(fun () ->
            Result.bind
              (infer_select ~scope ~stage:stage_number ~current ~name ~args)
              ~f:(fun output ->
                List.fold_result postfixes ~init:output ~f:apply_postfix_type))
      | Filter expression ->
        Result.bind (check_expr expression) ~f:(fun () ->
          if list_like current
          then Ok current
          else
            stage_error
              ~stage:stage_number
              ~current
              "filter requires a collection"
              "apply filter immediately after a collection selector such as .nodes")
      | Map expression ->
        Result.bind (check_expr expression) ~f:(fun () ->
          if list_like current
          then Ok List_value
          else
            stage_error
              ~stage:stage_number
              ~current
              "map requires a collection"
              "apply map immediately after a collection selector such as .entries")))
  |> Result.map ~f:(fun _ -> ())
;;

let%expect_test "stage types reject invalid pipelines before evaluation" =
  let check scope query =
    match Query_parser.parse query with
    | Error parse_error -> print_endline (Query_parser.render_error parse_error)
    | Ok query -> check ~scope query |> [%sexp_of: (unit, string) Result.t] |> print_s
  in
  check Catalog ".entries | filter(contains(.description, \"debugger\"))";
  check Manual ".node(\"Top\") | .text";
  check Manual ".nodes[0] | .text";
  check Manual ".nodes[0] | .text | .length";
  check Catalog ".categories[0] | .entries";
  check Manual ".summary | .nodes";
  check Catalog ".nodes";
  check Manual ".categories";
  check Catalog ".length";
  check Manual ".nodes | map(.name) | .menus";
  check Manual ".nodes | .length | filter(true)";
  [%expect
    {|
    (Ok ())
    (Ok ())
    (Ok ())
    (Ok ())
    (Ok ())
    (Ok ())
    (Error
      "Error[E_QUERY_TYPECHECK]: stage 1 has current type catalog_root: .nodes is not available in catalog scope\
     \nHint: use a catalog selector (.summary, .tree, .categories, .entries, .manuals, .search) or pass a manual scope, e.g. texiq MANUAL '.nodes'")
    (Error
      "Error[E_QUERY_TYPECHECK]: stage 1 has current type manual_root: .categories is not available in manual scope\
     \nHint: use a manual selector (.summary, .tree, .nodes, .node, .search, .menus, .xrefs, .indices, .anchors, .text) or query the catalog with texiq dir '.categories'")
    (Error
      "Error[E_QUERY_TYPECHECK]: stage 1 has current type catalog_root: .length requires a collection or string\
     \nHint: select a collection first, for example .manuals | .length or .entries | .length")
    (Error
      "Error[E_QUERY_TYPECHECK]: stage 3 has current type list_value: .menus requires a manual, node, or node collection\
     \nHint: use .node(\"Name\") or .nodes before this selector")
    (Error
      "Error[E_QUERY_TYPECHECK]: stage 3 has current type scalar: filter requires a collection\
     \nHint: apply filter immediately after a collection selector such as .nodes")
    |}]
;;
