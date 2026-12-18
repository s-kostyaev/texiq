open! Core

module Part = struct
  type t =
    { path : string
    ; contents : string
    ; logical_offset : int
    }
  [@@deriving sexp_of]
end

type t =
  { manual : Info_id.Manual.t
  ; main_path : string
  ; parts : Part.t list
  }
[@@deriving sexp_of]

type error =
  | Not_found of
      { requested : string
      ; searched : string list
      }
  | Invalid_manual_path of
      { requested : string
      ; reason : string
      }
  | Compression_error of Compression.error
  | Invalid_indirect_entry of
      { path : string
      ; line : string
      }
  | Too_many_indirect_parts of
      { path : string
      ; count : int
      ; max_parts : int
      }
[@@deriving sexp_of]

let file_exists path =
  try Stdlib.Sys.file_exists path && not (Stdlib.Sys.is_directory path) with
  | Sys_error _ -> false
;;

let max_indirect_parts = 4096
let max_displayed_searched = 8

let is_explicit_path requested =
  Filename.is_absolute requested
  || String.is_prefix requested ~prefix:"./"
  || String.is_prefix requested ~prefix:"../"
;;

let has_parent_traversal path =
  String.split path ~on:'/' |> List.exists ~f:(String.equal "..")
;;

let canonical_path path =
  try Filename_unix.realpath path with
  | _ -> path
;;

let is_within_directory ~dir path =
  String.equal dir "/" || String.is_prefix path ~prefix:(dir ^ "/")
;;

let candidate_names requested =
  if String.is_suffix requested ~suffix:".gz"
  then [ requested ]
  else if
    String.is_suffix requested ~suffix:".info"
    || String.is_suffix requested ~suffix:"-info"
    || String.is_suffix requested ~suffix:".inf"
  then [ requested; requested ^ ".gz" ]
  else
    List.concat_map
      [ requested; requested ^ ".info"; requested ^ "-info"; requested ^ ".inf" ]
      ~f:(fun path -> [ path; path ^ ".gz" ])
;;

let resolve_explicit_path requested =
  let candidates = candidate_names requested in
  match List.find candidates ~f:file_exists with
  | Some path -> Ok path
  | None -> Error (Not_found { requested; searched = candidates })
;;

let resolve_info_path ~directories requested =
  if
    String.is_empty (String.strip requested)
    || is_explicit_path requested
    || has_parent_traversal requested
    || String.mem requested '\000'
  then
    Error
      (Invalid_manual_path
         { requested
         ; reason = "manual identifier must be a relative Info name without './' or '..'"
         })
  else (
    let candidates =
      List.concat_map directories ~f:(fun directory ->
        List.map (candidate_names requested) ~f:(Filename.concat directory))
    in
    match List.find candidates ~f:file_exists with
    | Some path -> Ok path
    | None -> Error (Not_found { requested; searched = candidates }))
;;

let resolve_path ?(allow_explicit_path = false) ~directories requested =
  if allow_explicit_path && is_explicit_path requested
  then resolve_explicit_path requested
  else resolve_info_path ~directories requested
;;

let indirect_entries ~path contents =
  let lines = String.split_lines contents in
  let rec seek = function
    | [] -> Ok []
    | line :: rest ->
      if String.equal (String.strip line) "Indirect:" then parse [] rest else seek rest
  and parse entries = function
    | [] -> Ok (List.rev entries)
    | line :: rest ->
      let stripped = String.strip line in
      if
        String.is_empty stripped
        || String.is_prefix stripped ~prefix:"Tag Table:"
        || String.is_prefix stripped ~prefix:"End Tag Table"
        || String.is_prefix stripped ~prefix:"\031"
      then Ok (List.rev entries)
      else (
        match String.rsplit2 stripped ~on:':' with
        | Some (filename, offset) ->
          (match Int.of_string_opt (String.strip offset) with
           | Some offset -> parse ((String.strip filename, offset, line) :: entries) rest
           | None -> Error (Invalid_indirect_entry { path; line }))
        | None -> Error (Invalid_indirect_entry { path; line }))
  in
  seek lines
;;

let load_part ?max_bytes ~logical_offset path =
  Result.map_error (Compression.read_file ?max_bytes path) ~f:(fun error ->
    Compression_error error)
  |> Result.map ~f:(fun contents -> Part.{ path; contents; logical_offset })
;;

let validate_indirect_filename
      ~main_path
      ~directory
      ~real_dir
      ~real_main_dir
      ~line
      filename
  =
  if
    String.is_empty filename
    || Filename.is_absolute filename
    || has_parent_traversal filename
    || String.mem filename '\000'
  then Error (Invalid_indirect_entry { path = main_path; line })
  else (
    let raw_path = Filename.concat directory filename in
    let path =
      if file_exists raw_path || String.is_suffix raw_path ~suffix:".gz"
      then raw_path
      else if file_exists (raw_path ^ ".gz")
      then raw_path ^ ".gz"
      else raw_path
    in
    if file_exists path
    then (
      let real_part = canonical_path path in
      if
        is_within_directory ~dir:real_dir real_part
        || is_within_directory ~dir:real_main_dir real_part
      then Ok path
      else Error (Invalid_indirect_entry { path = main_path; line }))
    else Ok path)
;;

let load_resolved_path ?max_bytes main_path =
  let open Result.Let_syntax in
  let max_bytes = Option.value max_bytes ~default:Compression.default_max_bytes in
  let%bind main = load_part ~max_bytes ~logical_offset:0 main_path in
  let%bind indirect = indirect_entries ~path:main_path main.contents in
  let%bind () =
    if List.length indirect <= max_indirect_parts
    then Ok ()
    else
      Error
        (Too_many_indirect_parts
           { path = main_path
           ; count = List.length indirect
           ; max_parts = max_indirect_parts
           })
  in
  let directory = Filename.dirname main_path in
  let real_dir = canonical_path directory in
  let real_main_dir = Filename.dirname (canonical_path main_path) in
  let%bind _, fragments_rev =
    List.fold_result
      indirect
      ~init:(max_bytes - String.length main.contents, [])
      ~f:(fun (remaining, fragments) (filename, logical_offset, raw_line) ->
        let%bind path =
          validate_indirect_filename
            ~main_path
            ~directory
            ~real_dir
            ~real_main_dir
            ~line:raw_line
            filename
        in
        let%map part = load_part ~max_bytes:remaining ~logical_offset:0 path in
        let first_node_local =
          String.index part.contents '\031' |> Option.value ~default:0
        in
        ( remaining - String.length part.contents
        , { part with logical_offset = logical_offset - first_node_local } :: fragments ))
  in
  let fragments = List.rev fragments_rev in
  let manual_name =
    let basename = Filename.basename main_path in
    let basename =
      Option.value (String.chop_suffix basename ~suffix:".gz") ~default:basename
    in
    List.find_map [ ".info"; "-info"; ".inf" ] ~f:(fun suffix ->
      String.chop_suffix basename ~suffix)
    |> Option.value ~default:basename
  in
  let%map manual =
    Info_id.Manual.of_string manual_name
    |> Result.map_error ~f:(fun error ->
      Invalid_indirect_entry { path = main_path; line = Error.to_string_hum error })
  in
  { manual; main_path; parts = main :: fragments }
;;

let load ?max_bytes ?(allow_explicit_path = false) ~directories requested =
  let open Result.Let_syntax in
  let%bind main_path = resolve_path ~allow_explicit_path ~directories requested in
  load_resolved_path ?max_bytes main_path
;;

let error_message = function
  | Not_found { requested; searched } ->
    let count = List.length searched in
    if count = 0
    then sprintf "manual %S not found (no search directories configured)" requested
    else (
      let shown = List.take searched max_displayed_searched |> String.concat ~sep:", " in
      let suffix =
        if count > max_displayed_searched
        then sprintf " (+%d more)" (count - max_displayed_searched)
        else ""
      in
      sprintf "manual %S not found (searched: %s%s)" requested shown suffix)
  | Invalid_manual_path { requested; reason } ->
    sprintf "invalid manual identifier %S: %s" requested reason
  | Compression_error (Compression.Io_error { path; message }) ->
    sprintf "unable to read %s: %s" path message
  | Compression_error (Compression.Malformed_compression { path; message }) ->
    sprintf "invalid compressed stream in %s: %s" path message
  | Compression_error (Compression.Limit_exceeded { path; max_bytes }) ->
    sprintf "%s exceeds the %d-byte loader limit" path max_bytes
  | Invalid_indirect_entry { path; line } ->
    sprintf "invalid Indirect table entry in %s: %S" path line
  | Too_many_indirect_parts { path; count; max_parts } ->
    sprintf "%s declares %d indirect parts (limit %d)" path count max_parts
;;

let manual t = t.manual
let main_path t = t.main_path
let parts t = t.parts

let%expect_test "manual candidate order follows Info conventions" =
  candidate_names "sample" |> List.iter ~f:print_endline;
  [%expect
    {|
    sample
    sample.gz
    sample.info
    sample.info.gz
    sample-info
    sample-info.gz
    sample.inf
    sample.inf.gz
    |}]
;;

let%expect_test "split parts retain declared logical offsets" =
  let main_path = Stdlib.Filename.temp_file "texiq-info-split" ".info" in
  let part_path = main_path ^ "-1" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all part_path ~data:"fragment";
      Out_channel.write_all
        main_path
        ~data:(sprintf "Indirect:\n%s: 1024\nTag Table:\n" (Filename.basename part_path));
      match load ~allow_explicit_path:true ~directories:[] main_path with
      | Error error -> print_s [%sexp (error : error)]
      | Ok source ->
        List.iter source.parts ~f:(fun part ->
          printf
            "%s offset=%d\n"
            (if String.equal part.path main_path then "main" else "part")
            part.logical_offset))
    ~finally:(fun () ->
      List.iter [ main_path; part_path ] ~f:(fun path ->
        if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path));
  [%expect
    {|
    main offset=0
    part offset=1024
    |}]
;;

let%expect_test "split manual expansion limit is aggregate" =
  let main_path = Stdlib.Filename.temp_file "texiq-info-budget" ".info" in
  let part_paths = List.map [ "-1"; "-2" ] ~f:(( ^ ) main_path) in
  Exn.protect
    ~f:(fun () ->
      List.iter part_paths ~f:(fun path -> Out_channel.write_all path ~data:"12345678");
      let main_contents =
        sprintf
          "Indirect:\n%s: 100\n%s: 200\nTag Table:\n"
          (Filename.basename (List.nth_exn part_paths 0))
          (Filename.basename (List.nth_exn part_paths 1))
      in
      Out_channel.write_all main_path ~data:main_contents;
      match
        load
          ~allow_explicit_path:true
          ~max_bytes:(String.length main_contents + 8)
          ~directories:[]
          main_path
      with
      | Error (Compression_error (Compression.Limit_exceeded _)) ->
        print_endline "aggregate-limit-exceeded"
      | result -> print_s [%sexp (result : (t, error) Result.t)])
    ~finally:(fun () ->
      List.iter (main_path :: part_paths) ~f:(fun path ->
        if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path));
  [%expect {| aggregate-limit-exceeded |}]
;;

let%expect_test "indirect part count is bounded before fragment I/O" =
  let main_path = Stdlib.Filename.temp_file "texiq-info-parts" ".info" in
  Exn.protect
    ~f:(fun () ->
      let entries =
        List.init (max_indirect_parts + 1) ~f:(fun index ->
          sprintf "part-%d: %d" index index)
        |> String.concat ~sep:"\n"
      in
      Out_channel.write_all main_path ~data:("Indirect:\n" ^ entries ^ "\nTag Table:\n");
      match load ~allow_explicit_path:true ~directories:[] main_path with
      | Error (Too_many_indirect_parts { count; max_parts; _ }) ->
        printf "count=%d max=%d\n" count max_parts
      | result -> print_s [%sexp (result : (t, error) Result.t)])
    ~finally:(fun () ->
      if Stdlib.Sys.file_exists main_path then Stdlib.Sys.remove main_path);
  [%expect {| count=4097 max=4096 |}]
;;

let%expect_test "bare names and subdir IDs resolve in Info directories without CWD hijack"
  =
  let root = Core_unix.mkdtemp "/tmp/texiq-source-cwd-XXXXXX" in
  let cwd_dir = Filename.concat root "cwd" in
  let info_dir = Filename.concat root "info" in
  let sub_dir = Filename.concat info_dir "emacs-29" in
  let previous_cwd = Core_unix.getcwd () in
  Exn.protect
    ~f:(fun () ->
      Core_unix.mkdir cwd_dir;
      Core_unix.mkdir info_dir;
      Core_unix.mkdir sub_dir;
      Out_channel.write_all (Filename.concat cwd_dir "make") ~data:"hijack";
      Out_channel.write_all (Filename.concat info_dir "make.info") ~data:"real-make";
      Out_channel.write_all (Filename.concat sub_dir "org.info") ~data:"real-org";
      Core_unix.chdir cwd_dir;
      let resolved_make =
        resolve_path ~allow_explicit_path:true ~directories:[ info_dir ] "make"
        |> Result.ok
        |> Option.value_exn
      in
      let resolved_explicit =
        resolve_path ~allow_explicit_path:true ~directories:[ info_dir ] "./make"
        |> Result.ok
        |> Option.value_exn
      in
      let rejected_catalog_explicit =
        resolve_path ~allow_explicit_path:false ~directories:[ info_dir ] "./make"
      in
      let resolved_subdir =
        resolve_path ~allow_explicit_path:true ~directories:[ info_dir ] "emacs-29/org"
        |> Result.ok
        |> Option.value_exn
      in
      printf "bare-make=%s\n" (In_channel.read_all resolved_make);
      printf "explicit-make=%s\n" (In_channel.read_all resolved_explicit);
      printf "catalog-explicit-ok=%b\n" (Result.is_ok rejected_catalog_explicit);
      printf "subdir-org=%s\n" (In_channel.read_all resolved_subdir))
    ~finally:(fun () ->
      Core_unix.chdir previous_cwd;
      List.iter
        [ Filename.concat cwd_dir "make"
        ; Filename.concat info_dir "make.info"
        ; Filename.concat sub_dir "org.info"
        ]
        ~f:(fun path -> if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path);
      List.iter [ sub_dir; info_dir; cwd_dir; root ] ~f:(fun dir ->
        if Stdlib.Sys.file_exists dir then Core_unix.rmdir dir));
  [%expect
    {|
    bare-make=real-make
    explicit-make=hijack
    catalog-explicit-ok=false
    subdir-org=real-org
    |}]
;;

let%expect_test "escaping Indirect entries are rejected" =
  let root = Core_unix.mkdtemp "/tmp/texiq-source-escape-XXXXXX" in
  let info_dir = Filename.concat root "info" in
  let secret = Filename.concat root "secret.info" in
  let main_dotdot = Filename.concat info_dir "dotdot.info" in
  let main_symlink = Filename.concat info_dir "symlink.info" in
  let escape_link = Filename.concat info_dir "escape-1" in
  Exn.protect
    ~f:(fun () ->
      Core_unix.mkdir info_dir;
      Out_channel.write_all secret ~data:"SECRET";
      Out_channel.write_all
        main_dotdot
        ~data:"Indirect:\n../secret.info: 100\nTag Table:\n";
      Core_unix.symlink ~target:secret ~link_name:escape_link;
      Out_channel.write_all main_symlink ~data:"Indirect:\nescape-1: 100\nTag Table:\n";
      List.iter
        [ "dotdot", main_dotdot; "symlink", main_symlink ]
        ~f:(fun (label, path) ->
          match load ~allow_explicit_path:true ~directories:[] path with
          | Error (Invalid_indirect_entry _) -> printf "%s=rejected\n" label
          | other ->
            printf
              "%s=%s\n"
              label
              (Sexp.to_string_hum [%sexp (other : (t, error) Result.t)])))
    ~finally:(fun () ->
      List.iter [ escape_link; main_symlink; main_dotdot; secret ] ~f:(fun path ->
        try Stdlib.Sys.remove path with
        | _ -> ());
      List.iter [ info_dir; root ] ~f:(fun dir ->
        if Stdlib.Sys.file_exists dir then Core_unix.rmdir dir));
  [%expect
    {|
    dotdot=rejected
    symlink=rejected
    |}]
;;
