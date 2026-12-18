open! Core

let format_type =
  Command.Arg_type.of_alist_exn [ "text", Render.Text; "json", Json; "jsonl", Jsonl ]
;;

let print_outcome (outcome : Engine.outcome) =
  Option.iter outcome.stdout ~f:(fun output ->
    Out_channel.output_string Out_channel.stdout output;
    if not (String.is_suffix output ~suffix:"\n")
    then Out_channel.output_char Out_channel.stdout '\n');
  List.iter outcome.stderr ~f:(fun line -> eprintf "%s\n" line);
  if not (Int.equal outcome.exit_status 0) then Stdlib.exit outcome.exit_status
;;

let usage_error ~hint message =
  Diagnostic.create ~code:Usage ~severity:Error ~exit_class:Usage ~message ~hint ()
  |> Diagnostic.render
  |> eprintf "%s\n";
  Stdlib.exit 1
;;

let command =
  Command.basic
    ~summary:"Query GNU Info manuals without reading entire contents"
    ~readme:(fun () ->
      "With no SCOPE, texiq queries the merged (dir)Top catalog. Use a manual name or \
       explicit path (starting with /, ./, or ../) to query one manual.")
    (let%map_open.Command positional = anon (sequence ("SCOPE [QUERY]" %: string))
     and directories =
       flag
         "--directory"
         (listed string)
         ~aliases:[ "-d" ]
         ~doc:"DIR Prepend an Info search directory (repeatable)."
     and emacs =
       flag
         "--emacs"
         no_arg
         ~doc:" Prepend the active Emacs Info-directory-list via emacsclient."
     and strict = flag "--strict" no_arg ~doc:" Fail on incomplete parse coverage."
     and format =
       flag
         "--format"
         (optional_with_default Render.Text format_type)
         ~doc:"FORMAT Output format: text, json, or jsonl (default text)."
     and raw_output =
       flag "--raw-output" no_arg ~doc:" Emit scalar strings without framing."
     and max_results =
       flag
         "--max-results"
         (optional_with_default 50 int)
         ~doc:"N Maximum collection items rendered (default 50)."
     and all_results =
       flag "--all-results" no_arg ~doc:" Disable the result rendering cap."
     in
     fun () ->
       if (not all_results) && max_results < 0
       then
         usage_error
           ~hint:"pass a non-negative integer to --max-results or use --all-results"
           "--max-results must be non-negative";
       if raw_output && not (Render.equal_format format Render.Text)
       then
         usage_error
           ~hint:"omit --format or pass --format text when using --raw-output"
           "--raw-output requires --format text";
       let scope, query =
         match positional with
         | [] -> None, None
         | [ scope ] -> Some scope, None
         | [ scope; query ] -> Some scope, Some query
         | _ ->
           usage_error
             ~hint:"run texiq [OPTIONS] [SCOPE] [QUERY], quoting the query expression"
             "expected at most SCOPE and QUERY"
       in
       let max_results = if all_results then None else Some max_results in
       Engine.execute
         { scope; query; directories; emacs; strict; format; raw_output; max_results }
       |> print_outcome)
;;
