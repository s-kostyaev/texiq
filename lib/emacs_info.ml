open! Core

type error =
  | Client_failed of
      { program : string
      ; status : string
      ; output : string
      }
  | Invalid_output of
      { output : string
      ; reason : string
      }
[@@deriving sexp_of]

let expression =
  "(progn (require 'info) (mapconcat (lambda (directory) (mapconcat (lambda (byte) \
   (format \"%02x\" byte)) (string-to-list (encode-coding-string directory 'utf-8)) \
   \"\")) Info-directory-list \"\\n\"))"
;;

let bounded_output output =
  let max_length = 4096 in
  if String.length output <= max_length
  then output
  else String.prefix output max_length ^ "..."
;;

let decode_nibble = function
  | '0' .. '9' as character -> Ok (Char.to_int character - Char.to_int '0')
  | 'a' .. 'f' as character -> Ok (10 + Char.to_int character - Char.to_int 'a')
  | 'A' .. 'F' as character -> Ok (10 + Char.to_int character - Char.to_int 'A')
  | character -> Or_error.errorf "invalid hexadecimal character %C" character
;;

let decode_hex encoded =
  let open Or_error.Let_syntax in
  if Int.rem (String.length encoded) 2 <> 0
  then Or_error.error_string "hexadecimal path has odd length"
  else
    List.init
      (String.length encoded / 2)
      ~f:(fun index ->
        let%bind high = decode_nibble encoded.[index * 2] in
        let%map low = decode_nibble encoded.[(index * 2) + 1] in
        Char.of_int_exn ((high * 16) + low))
    |> Or_error.all
    |> Or_error.map ~f:String.of_char_list
;;

let parse_output output =
  let stripped = String.strip output in
  let invalid reason =
    Error (Invalid_output { output = bounded_output stripped; reason })
  in
  if
    String.length stripped < 2
    || (not (Char.equal stripped.[0] '"'))
    || not (Char.equal stripped.[String.length stripped - 1] '"')
  then invalid "emacsclient did not return a Lisp string"
  else (
    let encoded = String.sub stripped ~pos:1 ~len:(String.length stripped - 2) in
    if String.is_empty encoded
    then Ok []
    else
      String.substr_replace_all encoded ~pattern:"\\n" ~with_:"\n"
      |> String.split_lines
      |> List.map ~f:(fun path ->
        decode_hex path
        |> Result.map_error ~f:(fun error ->
          Invalid_output
            { output = bounded_output stripped; reason = Error.to_string_hum error }))
      |> Result.all)
;;

let default_timeout_sec = 6.0
let max_stdout_bytes = 256 * 1024
let max_stderr_drain_bytes = 512 * 1024
let max_stderr_store_bytes = 8 * 1024

let child_env () =
  Core_unix.environment ()
  |> Array.to_list
  |> List.filter ~f:(fun entry ->
    not (String.is_prefix entry ~prefix:"ALTERNATE_EDITOR="))
;;

let rec waitpid_no_eintr pid =
  try Core_unix.waitpid pid with
  | Core_unix.Unix_error (EINTR, _, _) -> waitpid_no_eintr pid
;;

let rec read_no_eintr fd ~buf ~pos ~len =
  try Core_unix.read fd ~buf ~pos ~len with
  | Core_unix.Unix_error (EINTR, _, _) -> read_no_eintr fd ~buf ~pos ~len
;;

let rec select_no_eintr ~read ~deadline =
  let remaining = deadline -. Core_unix.gettimeofday () in
  if Float.(remaining <= 0.0)
  then `Timed_out
  else (
    try
      let selected =
        Core_unix.select
          ~read
          ~write:[]
          ~except:[]
          ~timeout:(`After (Time_ns.Span.of_sec remaining))
          ()
      in
      `Ready selected.read
    with
    | Core_unix.Unix_error (EINTR, _, _) -> select_no_eintr ~read ~deadline)
;;

let run ~program ~timeout_sec =
  try
    let process =
      Core_unix.create_process_env
        ~prog:program
        ~args:
          [ "--alternate-editor=false"; "--quiet"; "--timeout=5"; "--eval"; expression ]
        ~env:(`Replace_raw (child_env ()))
        ()
    in
    Core_unix.close process.stdin;
    let stdout_open = ref true in
    let stderr_open = ref true in
    let close_fd fd is_open =
      if !is_open
      then (
        is_open := false;
        try Core_unix.close fd with
        | _ -> ())
    in
    let reaped = ref false in
    let kill_and_reap () =
      if not !reaped
      then (
        reaped := true;
        (try Signal_unix.send_i Signal.kill (`Pid process.pid) with
         | _ -> ());
        ignore (waitpid_no_eintr process.pid : Core_unix.Exit_or_signal.t))
    in
    Exn.protect
      ~f:(fun () ->
        let stdout_buf = Buffer.create 256 in
        let stderr_buf = Buffer.create 256 in
        let stdout_total = ref 0 in
        let stderr_total = ref 0 in
        let abort_reason = ref None in
        let chunk = Bytes.create 4096 in
        let deadline = Core_unix.gettimeofday () +. timeout_sec in
        while (!stdout_open || !stderr_open) && Option.is_none !abort_reason do
          let read_fds =
            (if !stdout_open then [ process.stdout ] else [])
            @ if !stderr_open then [ process.stderr ] else []
          in
          match select_no_eintr ~read:read_fds ~deadline with
          | `Timed_out | `Ready [] -> abort_reason := Some "emacsclient timed out"
          | `Ready ready ->
            List.iter ready ~f:(fun fd ->
              if Option.is_none !abort_reason
              then (
                let is_stdout = Poly.equal fd process.stdout in
                let flag = if is_stdout then stdout_open else stderr_open in
                let count =
                  read_no_eintr fd ~buf:chunk ~pos:0 ~len:(Bytes.length chunk)
                in
                if count = 0
                then close_fd fd flag
                else if is_stdout
                then (
                  stdout_total := !stdout_total + count;
                  if !stdout_total > max_stdout_bytes
                  then
                    abort_reason
                    := Some
                         (sprintf
                            "emacsclient stdout exceeded %d-byte limit"
                            max_stdout_bytes)
                  else Buffer.add_subbytes stdout_buf chunk ~pos:0 ~len:count)
                else (
                  stderr_total := !stderr_total + count;
                  let room = max_stderr_store_bytes - Buffer.length stderr_buf in
                  if room > 0
                  then
                    Buffer.add_subbytes stderr_buf chunk ~pos:0 ~len:(Int.min room count);
                  if !stderr_total > max_stderr_drain_bytes
                  then
                    abort_reason
                    := Some
                         (sprintf
                            "emacsclient stderr exceeded %d-byte limit"
                            max_stderr_drain_bytes))))
        done;
        close_fd process.stdout stdout_open;
        close_fd process.stderr stderr_open;
        match !abort_reason with
        | Some reason ->
          kill_and_reap ();
          Error (`Exit_non_zero 124), "", reason
        | None ->
          reaped := true;
          let status = waitpid_no_eintr process.pid in
          status, Buffer.contents stdout_buf, Buffer.contents stderr_buf)
      ~finally:(fun () ->
        close_fd process.stdout stdout_open;
        close_fd process.stderr stderr_open;
        if not !reaped then kill_and_reap ())
  with
  | exn ->
    ( Error (`Exit_non_zero 127)
    , ""
    , sprintf "unable to start or read %s: %s" program (Exn.to_string exn) )
;;

let directories ?(program = "emacsclient") ?(timeout_sec = default_timeout_sec) () =
  let status, stdout, stderr = run ~program ~timeout_sec in
  match status with
  | Ok () -> parse_output stdout
  | Error _ ->
    let output = if String.is_empty (String.strip stderr) then stdout else stderr in
    Error
      (Client_failed
         { program
         ; status = Core_unix.Exit_or_signal.to_string_hum status
         ; output = bounded_output (String.strip output)
         })
;;

let%expect_test "hex-encoded Emacs directories are decoded without path ambiguity" =
  let result =
    parse_output "\"2f746d702f696e666f\\n2f55736572732f656d61637320696e666f\""
  in
  print_s ([%sexp_of: (string list, error) Result.t] result);
  [%expect {| (Ok (/tmp/info "/Users/emacs info")) |}]
;;

let%expect_test "malformed emacsclient output remains a typed error" =
  let result = parse_output "not-a-lisp-string" in
  print_s ([%sexp_of: (string list, error) Result.t] result);
  [%expect
    {|
    (Error
     (Invalid_output (output not-a-lisp-string)
      (reason "emacsclient did not return a Lisp string")))
    |}]
;;

let with_fake_emacsclient ~script f =
  let path = Stdlib.Filename.temp_file "texiq-fake-emacsclient" ".sh" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all path ~data:script;
      Core_unix.chmod path ~perm:0o755;
      f path)
    ~finally:(fun () -> if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path)
;;

let%expect_test
    "emacsclient enforces --alternate-editor=false and strips ALTERNATE_EDITOR"
  =
  let script =
    "#!/bin/sh\n\
     case \"$*\" in\n\
     *--alternate-editor=false*) ;;\n\
     *) echo \"missing alternate-editor flag: $*\" >&2; exit 3 ;;\n\
     esac\n\
     if [ -n \"${ALTERNATE_EDITOR+x}\" ]; then\n\
     echo \"ALTERNATE_EDITOR leaked: $ALTERNATE_EDITOR\" >&2\n\
     exit 4\n\
     fi\n\
     printf '\"2f746d702f6f6b\"\\n'\n"
  in
  let previous = Stdlib.Sys.getenv_opt "ALTERNATE_EDITOR" in
  Exn.protect
    ~f:(fun () ->
      Core_unix.putenv ~key:"ALTERNATE_EDITOR" ~data:"vim";
      with_fake_emacsclient ~script (fun program ->
        print_s ([%sexp_of: (string list, error) Result.t] (directories ~program ()))))
    ~finally:(fun () ->
      match previous with
      | Some value -> Core_unix.putenv ~key:"ALTERNATE_EDITOR" ~data:value
      | None -> Core_unix.unsetenv "ALTERNATE_EDITOR");
  [%expect {| (Ok (/tmp/ok)) |}]
;;

let%expect_test
    "large stderr (>128 KiB) drains concurrently without deadlock and bounds memory"
  =
  let script_ok =
    "#!/bin/sh\n\
     awk 'BEGIN { for (i = 0; i < 2048; i++) printf \
     \"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\\n\" \
     }' >&2\n\
     printf '\"2f746d702f6f6b\"\\n'\n"
  in
  with_fake_emacsclient ~script:script_ok (fun program ->
    print_s ([%sexp_of: (string list, error) Result.t] (directories ~program ())));
  let script_fail =
    "#!/bin/sh\n\
     awk 'BEGIN { for (i = 0; i < 2048; i++) printf \
     \"0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef\\n\" \
     }' >&2\n\
     exit 7\n"
  in
  with_fake_emacsclient ~script:script_fail (fun program ->
    match directories ~program () with
    | Error (Client_failed { output; _ }) ->
      printf "failed-bounded=%b\n" (String.length output <= 4099)
    | other -> print_s ([%sexp_of: (string list, error) Result.t] other));
  let script_timeout = "#!/bin/sh\nsleep 10\n" in
  with_fake_emacsclient ~script:script_timeout (fun program ->
    match directories ~program ~timeout_sec:0.2 () with
    | Error (Client_failed { output; _ }) -> printf "timeout=%s\n" output
    | other -> print_s ([%sexp_of: (string list, error) Result.t] other));
  [%expect
    {|
    (Ok (/tmp/ok))
    failed-bounded=true
    timeout=emacsclient timed out
    |}]
;;
