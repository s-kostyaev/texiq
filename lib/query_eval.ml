open! Core

let query_error ~code ~hint message =
  Diagnostic.create ~code ~severity:Error ~exit_class:Usage ~message ~hint ()
  |> Diagnostic.render
  |> Result.fail
;;

module Value = struct
  type t =
    | Null
    | Bool of bool
    | Int of int
    | String of string
    | Object of (string * t) list
    | List of t list
  [@@deriving sexp_of, compare, equal]

  let field value name =
    match value with
    | Object fields ->
      (match List.Assoc.find fields ~equal:String.equal name with
       | Some value -> Ok value
       | None ->
         let available = fields |> List.map ~f:fst |> String.concat ~sep:", " in
         query_error
           ~code:Query_field
           ~hint:(sprintf "use one of the available fields: %s" available)
           (sprintf "unknown field %S; available fields: %s" name available))
    | _ ->
      query_error
        ~code:Query_type
        ~hint:"apply field access to an object value or use map(.field) on a collection"
        (sprintf "field .%s requires an object" name)
  ;;

  let rec to_yojson = function
    | Null -> `Null
    | Bool value -> `Bool value
    | Int value -> `Int value
    | String value -> `String value
    | Object fields ->
      `Assoc (List.map fields ~f:(fun (key, value) -> key, to_yojson value))
    | List values -> `List (List.map values ~f:to_yojson)
  ;;
end

type selector =
  current:Value.t -> name:string -> args:Value.t list -> (Value.t, string) Result.t

let literal = function
  | Query_ast.String value -> Value.String value
  | Int value -> Int value
  | Bool value -> Bool value
  | Null -> Null
;;

let rec eval_expr ~current = function
  | Query_ast.Literal value -> Ok (literal value)
  | Field path ->
    List.fold_result path ~init:current ~f:(fun value field -> Value.field value field)
  | Call (name, expressions) ->
    let open Result.Let_syntax in
    let%bind arguments = List.map expressions ~f:(eval_expr ~current) |> Result.all in
    eval_call name arguments
  | Compare (operator, left, right) ->
    let open Result.Let_syntax in
    let%bind left = eval_expr ~current left in
    let%bind right = eval_expr ~current right in
    let%map result = compare_values operator left right in
    Value.Bool result
  | And (left, right) -> eval_boolean_pair ~current ~operator:( && ) left right
  | Or (left, right) -> eval_boolean_pair ~current ~operator:( || ) left right

and eval_call name arguments =
  let string_pair function_name f =
    match arguments with
    | [ Value.String left; String right ] -> Ok (Value.Bool (f left right))
    | _ ->
      query_error
        ~code:Query_type
        ~hint:(sprintf "pass two string values to %s(value, pattern)" function_name)
        (sprintf "%s expects two string arguments" function_name)
  in
  match name with
  | "contains" ->
    string_pair name (fun value substring -> String.is_substring value ~substring)
  | "startswith" -> string_pair name (fun value prefix -> String.is_prefix value ~prefix)
  | "endswith" -> string_pair name (fun value suffix -> String.is_suffix value ~suffix)
  | _ ->
    query_error
      ~code:Query_function
      ~hint:"supported expression functions are contains, startswith, and endswith"
      (sprintf "unknown function %S" name)

and compare_values operator left right =
  match operator with
  | Query_ast.Equal -> Ok (Value.equal left right)
  | Not_equal -> Ok (not (Value.equal left right))
  | (Less | Less_or_equal | Greater | Greater_or_equal) as operator ->
    let comparison =
      match left, right with
      | Value.Int left, Int right -> Some (Int.compare left right)
      | String left, String right -> Some (String.compare left right)
      | Bool left, Bool right -> Some (Bool.compare left right)
      | _ -> None
    in
    (match comparison with
     | None ->
       query_error
         ~code:Query_type
         ~hint:"compare two integers, two strings, or two booleans"
         "ordered comparison requires operands of the same scalar type"
     | Some comparison ->
       Ok
         (match operator with
          | Less -> comparison < 0
          | Less_or_equal -> comparison <= 0
          | Greater -> comparison > 0
          | Greater_or_equal -> comparison >= 0
          | Equal | Not_equal -> assert false))

and eval_boolean_pair ~current ~operator left right =
  let open Result.Let_syntax in
  let%bind left = eval_expr ~current left in
  let%bind right = eval_expr ~current right in
  match left, right with
  | Value.Bool left, Bool right -> Ok (Value.Bool (operator left right))
  | _ ->
    query_error
      ~code:Query_type
      ~hint:"use boolean comparisons or contains/startswith/endswith with 'and'/'or'"
      "'and' and 'or' require boolean operands"
;;

let normalize_index length index = if index < 0 then length + index else index

let apply_postfix value = function
  | Query_ast.Field_access field -> Value.field value field
  | Index index ->
    (match value with
     | Value.List values ->
       let normalized = normalize_index (List.length values) index in
       (match List.nth values normalized with
        | Some value -> Ok value
        | None ->
          query_error
            ~code:Query_index
            ~hint:
              (sprintf
                 "check collection size with .length (collection has %d item(s))"
                 (List.length values))
            (sprintf "index %d is out of bounds" index))
     | _ ->
       query_error
         ~code:Query_type
         ~hint:"apply [index] to a collection such as .nodes or .entries"
         "indexing requires a collection")
  | Slice (start, finish) ->
    (match value with
     | Value.List values ->
       let length = List.length values in
       let boundary default = function
         | None -> default
         | Some value -> normalize_index length value |> Int.max 0 |> Int.min length
       in
       let start = boundary 0 start in
       let finish = boundary length finish in
       let slice_length = Int.max 0 (finish - start) in
       Ok (Value.List (List.slice values start (start + slice_length)))
     | _ ->
       query_error
         ~code:Query_type
         ~hint:"apply [start:end] to a collection such as .nodes or .entries"
         "slicing requires a collection")
;;

let builtin_selector ~current ~name =
  match name, current with
  | "length", Value.List values -> Some (Ok (Value.Int (List.length values)))
  | "length", String value -> Some (Ok (Value.Int (String.length value)))
  | "length", _ ->
    Some
      (query_error
         ~code:Query_type
         ~hint:
           "select a collection or string first, for example .nodes | .length or \
            .entries | .length"
         ".length requires a collection or string")
  | _ -> None
;;

let apply_select ~selector current ~name ~args ~postfixes =
  let open Result.Let_syntax in
  let%bind args = List.map args ~f:(eval_expr ~current) |> Result.all in
  let%bind selected =
    match builtin_selector ~current ~name with
    | Some result -> result
    | None ->
      (match selector ~current ~name ~args with
       | Ok value -> Ok value
       | Error selector_error ->
         (match args with
          | [] ->
            (match Value.field current name with
             | Ok value -> Ok value
             | Error _ -> Error selector_error)
          | _ -> Error selector_error))
  in
  List.fold_result postfixes ~init:selected ~f:apply_postfix
;;

let apply_stage ~selector current = function
  | Query_ast.Select { name; args; postfixes } ->
    apply_select ~selector current ~name ~args ~postfixes
  | Filter expression ->
    (match current with
     | Value.List values ->
       let open Result.Let_syntax in
       let%map kept =
         List.filter_map values ~f:(fun value ->
           match eval_expr ~current:value expression with
           | Ok (Value.Bool true) -> Some (Ok value)
           | Ok (Bool false) -> None
           | Ok _ ->
             Some
               (query_error
                  ~code:Query_type
                  ~hint:"use a comparison or contains/startswith/endswith in filter(...)"
                  "filter expression must be boolean")
           | Error error -> Some (Error error))
         |> Result.all
       in
       Value.List kept
     | _ ->
       query_error
         ~code:Query_type
         ~hint:"apply filter(...) immediately after a collection selector such as .nodes"
         "filter requires a collection")
  | Map expression ->
    (match current with
     | Value.List values ->
       Result.map
         (List.map values ~f:(fun value -> eval_expr ~current:value expression)
          |> Result.all)
         ~f:(fun values -> Value.List values)
     | _ ->
       query_error
         ~code:Query_type
         ~hint:"apply map(...) immediately after a collection selector such as .entries"
         "map requires a collection")
;;

let run ~selector ~initial query =
  List.fold_result query ~init:initial ~f:(apply_stage ~selector)
;;

let%expect_test "filter and map generic objects" =
  let initial =
    Value.List
      [ Object [ "name", String "Top"; "level", Int 0 ]
      ; Object [ "name", String "Child"; "level", Int 1 ]
      ]
  in
  let query =
    match Query_parser.parse ".items | filter(.level > 0) | map(.name)" with
    | Ok query -> query
    | Error error -> failwith (Query_parser.render_error error)
  in
  let selector ~current ~name ~args:_ =
    match name with
    | "items" -> Ok current
    | _ -> Error "unknown selector"
  in
  run ~selector ~initial query |> [%sexp_of: (Value.t, string) Result.t] |> print_s;
  [%expect {| (Ok (List ((String Child)))) |}]
;;
