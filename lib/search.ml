open! Core

module Pattern = struct
  type t =
    | Literal of string
    | Regex of
        { source : string
        ; case_sensitive : bool
        }
  [@@deriving compare, equal, sexp_of]

  let of_query_string string =
    match String.chop_prefix string ~prefix:"/" with
    | None -> Ok (Literal string)
    | Some rest ->
      (match String.rsplit2 rest ~on:'/' with
       | None -> Error "regex patterns must end with / or /i"
       | Some (source, flags) ->
         if String.for_all flags ~f:(fun flag -> Char.equal flag 'i')
         then Ok (Regex { source; case_sensitive = not (String.mem flags 'i') })
         else Error (sprintf "unsupported regex flags: %s" flags))
  ;;
end

module Match = struct
  type t =
    { manual : Info_id.Manual.t
    ; node : Info_id.Node.t
    ; source_path : string
    ; byte : int
    ; line : int
    ; column : int
    ; matched : string
    ; snippet : string
    }
  [@@deriving compare, equal, sexp_of]
end

type error =
  | Invalid_regex of
      { source : string
      ; reason : string
      }
[@@deriving sexp_of]

let max_matched_bytes = 256
let max_snippet_bytes = 512

let error_message = function
  | Invalid_regex { source; reason } -> sprintf "invalid regex /%s/: %s" source reason
;;

let validate = function
  | Pattern.Literal _ -> Ok ()
  | Regex { source; case_sensitive } ->
    let options = { Re2.Options.default with case_sensitive } in
    Result.map_error (Re2.create ~options source) ~f:(fun err ->
      Invalid_regex { source; reason = Error.to_string_hum err })
    |> Result.map ~f:(fun _ -> ())
;;

let literal_matches ~needle haystack =
  let needle = String.lowercase needle in
  let haystack_folded = String.lowercase haystack in
  if String.is_empty needle
  then []
  else (
    let rec loop position matches =
      match String.substr_index haystack_folded ~pos:position ~pattern:needle with
      | None -> List.rev matches
      | Some start -> loop (start + 1) ((start, String.length needle) :: matches)
    in
    loop 0 [])
;;

let regex_matches ~source ~case_sensitive haystack =
  let options = { Re2.Options.default with case_sensitive } in
  match Re2.create ~options source with
  | Error err -> Error (Invalid_regex { source; reason = Error.to_string_hum err })
  | Ok expression ->
    (match Re2.get_matches expression haystack with
     | Error err -> Error (Invalid_regex { source; reason = Error.to_string_hum err })
     | Ok matches ->
       Ok
         (List.map matches ~f:(fun match_ -> Re2.Match.get_pos_exn ~sub:(`Index 0) match_)))
;;

let line_and_column body position =
  String.prefix body position
  |> String.fold ~init:(1, 1) ~f:(fun (line, column) char ->
    if Char.equal char '\n' then line + 1, 1 else line, column + 1)
;;

let is_utf8_continuation byte = byte land 0xc0 = 0x80

let snap_utf8_start text pos =
  let len = String.length text in
  let rec forward i =
    if i < len && is_utf8_continuation (Char.to_int text.[i]) then forward (i + 1) else i
  in
  forward (Int.max 0 (Int.min len pos))
;;

let snap_utf8_end text pos =
  let len = String.length text in
  let pos = Int.max 0 (Int.min len pos) in
  if pos = len
  then len
  else (
    let rec back i =
      if i > 0 && is_utf8_continuation (Char.to_int text.[i]) then back (i - 1) else i
    in
    back pos)
;;

let bounded_utf8_slice ~max_bytes text =
  if String.length text <= max_bytes
  then text
  else (
    let stop = snap_utf8_end text max_bytes in
    String.sub text ~pos:0 ~len:stop ^ "...")
;;

let snippet ~radius body ~start ~length =
  let body_len = String.length body in
  let raw_start = Int.max 0 (start - radius) in
  let snippet_start = snap_utf8_start body raw_start in
  let raw_end = Int.min body_len (start + length + radius) in
  let capped_end = Int.min raw_end (snippet_start + max_snippet_bytes) in
  let truncated = capped_end < raw_end in
  let snippet_end = Int.max snippet_start (snap_utf8_end body capped_end) in
  let base =
    String.sub body ~pos:snippet_start ~len:(snippet_end - snippet_start)
    |> String.tr ~target:'\n' ~replacement:' '
    |> String.strip
  in
  if truncated then base ^ "..." else base
;;

let manual ?(snippet_radius = 80) manual pattern =
  let open Result.Let_syntax in
  let%bind () = validate pattern in
  let%map by_node =
    Manual.nodes manual
    |> List.map ~f:(fun node ->
      let%map matches =
        match pattern with
        | Pattern.Literal needle -> Ok (literal_matches ~needle node.body)
        | Regex { source; case_sensitive } ->
          regex_matches ~source ~case_sensitive node.body
      in
      List.map matches ~f:(fun (start, length) ->
        let relative_line, column = line_and_column node.body start in
        let raw_matched = String.sub node.body ~pos:start ~len:length in
        Match.
          { manual = Manual.id manual
          ; node = Manual.Node.name node
          ; source_path = node.source_path
          ; byte =
              (node.body_bytes.start
               +
               if start < Array.length node.body_raw_offsets
               then node.body_raw_offsets.(start)
               else start)
          ; line = node.lines.start + relative_line - 1
          ; column
          ; matched = bounded_utf8_slice ~max_bytes:max_matched_bytes raw_matched
          ; snippet = snippet ~radius:snippet_radius node.body ~start ~length
          }))
    |> Result.all
  in
  List.concat by_node
  |> List.sort ~compare:(fun left right ->
    [%compare: int * int] (left.byte, left.column) (right.byte, right.column))
;;

let%expect_test "literal and regex search retain stable byte and line locations" =
  let manual_id = Info_id.Manual.of_string_exn "sample" in
  let node_id = Info_id.Node.of_string_exn "Top" in
  let source =
    Source.
      { manual = manual_id
      ; main_path = "sample.info"
      ; parts = [ Part.{ path = "sample.info"; contents = ""; logical_offset = 0 } ]
      }
  in
  let body = "Alpha needle.\nAnother NEEDLE here." in
  let node =
    Manual.Node.
      { header =
          { file = Some "sample.info"
          ; node = node_id
          ; next = None
          ; prev = None
          ; up = None
          }
      ; source_path = "sample.info"
      ; bytes = { start = 0; end_ = 100 }
      ; body_bytes = { start = 20; end_ = 20 + String.length body }
      ; lines = { start = 4; end_ = 5 }
      ; body
      ; body_raw_offsets = Array.init (String.length body + 1) ~f:Fn.id
      ; menus = []
      ; xrefs = []
      ; indices = []
      ; anchors = []
      }
  in
  let document =
    Manual.create
      ~id:manual_id
      ~source
      ~encoding:None
      ~preamble:None
      ~nodes:[ node ]
      ~diagnostics:[]
  in
  let print_matches pattern =
    match manual ~snippet_radius:8 document pattern with
    | Error error -> print_s [%sexp (error : error)]
    | Ok matches ->
      List.iter matches ~f:(fun match_ ->
        printf
          "%d:%d byte=%d match=%s snippet=%S\n"
          match_.line
          match_.column
          match_.byte
          match_.matched
          match_.snippet)
  in
  print_matches (Pattern.Literal "needle");
  print_matches (Pattern.Regex { source = "n(e+)dle"; case_sensitive = false });
  [%expect
    {|
    4:7 byte=26 match=needle snippet="Alpha needle. Anothe"
    5:9 byte=42 match=NEEDLE snippet="Another NEEDLE here."
    4:7 byte=26 match=needle snippet="Alpha needle. Anothe"
    5:9 byte=42 match=NEEDLE snippet="Another NEEDLE here."
    |}]
;;

let%expect_test "slash patterns reject malformed delimiters and flags" =
  List.iter [ "/unterminated"; "/needle/m" ] ~f:(fun query ->
    match Pattern.of_query_string query with
    | Ok _ -> print_endline "unexpected success"
    | Error message -> print_endline message);
  [%expect
    {|
    regex patterns must end with / or /i
    unsupported regex flags: m
    |}]
;;

let%expect_test "literal matching retains overlapping occurrences" =
  print_s [%sexp (literal_matches ~needle:"ana" "banana" : (int * int) list)];
  [%expect {| ((1 3) (3 3)) |}]
;;

let%expect_test "UTF-8 snippets stay on scalar boundaries and cap wide regex matches" =
  let manual_id = Info_id.Manual.of_string_exn "utf8" in
  let node_id = Info_id.Node.of_string_exn "Top" in
  let source =
    Source.
      { manual = manual_id
      ; main_path = "utf8.info"
      ; parts = [ Part.{ path = "utf8.info"; contents = ""; logical_offset = 0 } ]
      }
  in
  let body =
    "prefix café — 🚀 needle 🚀 — café "
    ^ String.concat (List.init 400 ~f:(fun _ -> "café "))
  in
  let node =
    Manual.Node.
      { header =
          { file = Some "utf8.info"; node = node_id; next = None; prev = None; up = None }
      ; source_path = "utf8.info"
      ; bytes = { start = 0; end_ = String.length body }
      ; body_bytes = { start = 0; end_ = String.length body }
      ; lines = { start = 1; end_ = 1 }
      ; body
      ; body_raw_offsets = Array.init (String.length body + 1) ~f:Fn.id
      ; menus = []
      ; xrefs = []
      ; indices = []
      ; anchors = []
      }
  in
  let document =
    Manual.create
      ~id:manual_id
      ~source
      ~encoding:(Some "utf-8")
      ~preamble:None
      ~nodes:[ node ]
      ~diagnostics:[]
  in
  let all_valid =
    List.init 15 ~f:Fn.id
    |> List.for_all ~f:(fun radius ->
      match manual ~snippet_radius:radius document (Pattern.Literal "needle") with
      | Ok [ m ] ->
        Stdlib.String.is_valid_utf_8 m.snippet && Stdlib.String.is_valid_utf_8 m.matched
      | _ -> false)
  in
  printf "utf8-radii-valid=%b\n" all_valid;
  (match manual document (Pattern.Regex { source = ".*"; case_sensitive = true }) with
   | Ok (m :: _) ->
     printf
       "wide-matched-capped=%b wide-snippet-capped=%b utf8-valid=%b\n"
       (String.length m.matched <= max_matched_bytes + 3
        && String.is_suffix m.matched ~suffix:"...")
       (String.length m.snippet <= max_snippet_bytes + 3
        && String.is_suffix m.snippet ~suffix:"...")
       (Stdlib.String.is_valid_utf_8 m.matched && Stdlib.String.is_valid_utf_8 m.snippet)
   | _ -> print_endline "unexpected");
  (match validate (Pattern.Regex { source = "(unclosed"; case_sensitive = true }) with
   | Error (Invalid_regex { reason; _ } as err) ->
     printf
       "re2-has-reason=%b has-pattern=%b\n"
       (not (String.is_empty reason))
       (String.is_substring (error_message err) ~substring:"(unclosed")
   | Ok () -> print_endline "unexpected-ok");
  [%expect
    {|
    utf8-radii-valid=true
    wide-matched-capped=true wide-snippet-capped=true utf8-valid=true
    re2-has-reason=true has-pattern=true
    |}]
;;
