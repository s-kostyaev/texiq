open! Core

type format =
  | Text
  | Json
  | Jsonl
[@@deriving sexp_of, compare, equal]

let default_max_bytes = 256 * 1024

let truncation_hint =
  "narrow with slicing [0:N], filter(...), .tree(1), or pass --max-results N / \
   --all-results."
;;

let rec count_nested = function
  | Query_eval.Value.List values ->
    List.fold values ~init:0 ~f:(fun acc value -> acc + 1 + count_nested value)
  | Object fields ->
    List.fold fields ~init:0 ~f:(fun acc (_, value) -> acc + count_nested value)
  | Null | Bool _ | Int _ | String _ -> 0
;;

let rec shallow_byte_cost = function
  | Query_eval.Value.String value -> String.length value + 4
  | Int _ | Bool _ | Null -> 16
  | List _ -> 8
  | Object fields ->
    List.fold fields ~init:16 ~f:(fun acc (key, value) ->
      let value_cost =
        match value with
        | Query_eval.Value.List _ -> 4
        | _ -> shallow_byte_cost value
      in
      acc + String.length key + value_cost)
;;

let limit_value value max_results =
  match value, max_results with
  | _, None -> value, None
  | (Query_eval.Value.Null | Bool _ | Int _ | String _), Some _ -> value, None
  | (List _ | Object _), Some limit ->
    let remaining_items = ref (Int.max 0 limit) in
    let remaining_bytes = ref default_max_bytes in
    let total_items = ref 0 in
    let returned_items = ref 0 in
    let truncated = ref false in
    let rec visit_list values =
      List.fold values ~init:[] ~f:(fun acc value ->
        let cost = shallow_byte_cost value in
        if !remaining_items > 0 && (!returned_items = 0 || cost <= !remaining_bytes)
        then (
          Int.decr remaining_items;
          Int.incr returned_items;
          Int.incr total_items;
          remaining_bytes := Int.max 0 (!remaining_bytes - cost);
          visit_nested value :: acc)
        else (
          truncated := true;
          total_items := !total_items + 1 + count_nested value;
          acc))
      |> List.rev
    and visit_nested = function
      | Query_eval.Value.List values -> Query_eval.Value.List (visit_list values)
      | Object fields ->
        Object (List.map fields ~f:(fun (key, value) -> key, visit_nested value))
      | (Null | Bool _ | Int _ | String _) as scalar -> scalar
    in
    let bounded = visit_nested value in
    if !truncated then bounded, Some (!total_items, !returned_items) else bounded, None
;;

let rec text_lines ?(indent = 0) = function
  | Query_eval.Value.Null -> [ "null" ]
  | Bool value -> [ Bool.to_string value ]
  | Int value -> [ Int.to_string value ]
  | String value -> String.split_lines value
  | List values ->
    List.concat_map values ~f:(fun value ->
      match value with
      | Query_eval.Value.Object _ ->
        (match text_lines ~indent:(indent + 2) value with
         | [] -> [ String.make indent ' ' ^ "-" ]
         | first :: rest -> (String.make indent ' ' ^ "- " ^ String.strip first) :: rest)
      | _ ->
        let lines = text_lines ~indent:(indent + 2) value in
        (match lines with
         | [] -> [ sprintf "%s-" (String.make indent ' ') ]
         | first :: rest ->
           (String.make indent ' ' ^ "- " ^ first)
           :: List.map rest ~f:(fun line -> String.make (indent + 2) ' ' ^ line)))
  | Object fields ->
    List.concat_map fields ~f:(fun (key, value) ->
      match value with
      | Query_eval.Value.String value when not (String.mem value '\n') ->
        [ sprintf "%s%s=%s" (String.make indent ' ') key value ]
      | Int value -> [ sprintf "%s%s=%d" (String.make indent ' ') key value ]
      | Bool value -> [ sprintf "%s%s=%b" (String.make indent ' ') key value ]
      | Null -> [ sprintf "%s%s=null" (String.make indent ' ') key ]
      | _ ->
        sprintf "%s%s:" (String.make indent ' ') key
        :: text_lines ~indent:(indent + 2) value)
;;

let truncation_json_fields (total, returned) =
  [ "matched_total", `Int total
  ; "returned", `Int returned
  ; "truncated", `Bool true
  ; "hint", `String truncation_hint
  ]
;;

let json_envelope value truncation =
  let metadata = Option.value_map truncation ~default:[] ~f:truncation_json_fields in
  `Assoc
    ([ "schema_version", `Int 1; "data", Query_eval.Value.to_yojson value ] @ metadata)
;;

let jsonl_metadata_line truncation =
  `Assoc
    [ "schema_version", `Int 1; "metadata", `Assoc (truncation_json_fields truncation) ]
;;

let render ~format ~raw_output ~max_results value =
  let visible, truncation = limit_value value max_results in
  match format, raw_output, visible with
  | Text, true, Query_eval.Value.String value -> value
  | Text, _, _ ->
    let body = text_lines visible |> String.concat ~sep:"\n" in
    (match truncation with
     | None -> body
     | Some (total, returned) ->
       body
       ^ sprintf
           "\n\nmatched_total=%d\nreturned=%d\ntruncated=true\nHint: %s"
           total
           returned
           truncation_hint)
  | Json, _, _ -> Yojson.Safe.pretty_to_string (json_envelope visible truncation)
  | Jsonl, _, Query_eval.Value.List values ->
    let lines =
      List.map values ~f:(fun value ->
        `Assoc [ "schema_version", `Int 1; "data", Query_eval.Value.to_yojson value ])
    in
    let lines =
      match truncation with
      | None -> lines
      | Some truncation -> lines @ [ jsonl_metadata_line truncation ]
    in
    List.map lines ~f:Yojson.Safe.to_string |> String.concat ~sep:"\n"
  | Jsonl, _, _ ->
    let data_line =
      `Assoc [ "schema_version", `Int 1; "data", Query_eval.Value.to_yojson visible ]
    in
    let lines =
      match truncation with
      | None -> [ data_line ]
      | Some truncation -> [ data_line; jsonl_metadata_line truncation ]
    in
    List.map lines ~f:Yojson.Safe.to_string |> String.concat ~sep:"\n"
;;

let%expect_test "nested collections obey the recursive result budget" =
  let value =
    Query_eval.Value.Object
      [ "items", List [ String "one"; String "two"; String "three" ] ]
  in
  render ~format:Text ~raw_output:false ~max_results:(Some 2) value |> print_endline;
  [%expect
    {|
    items:
      - one
      - two

    matched_total=3
    returned=2
    truncated=true
    Hint: narrow with slicing [0:N], filter(...), .tree(1), or pass --max-results N / --all-results.
    |}]
;;

let%expect_test "jsonl reports root truncation with narrowing hint" =
  let value = Query_eval.Value.List [ String "one"; String "two" ] in
  render ~format:Jsonl ~raw_output:false ~max_results:(Some 1) value |> print_endline;
  [%expect
    {|
    {"schema_version":1,"data":"one"}
    {"schema_version":1,"metadata":{"matched_total":2,"returned":1,"truncated":true,"hint":"narrow with slicing [0:N], filter(...), .tree(1), or pass --max-results N / --all-results."}}
    |}]
;;
