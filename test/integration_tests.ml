open! Core

let us = Char.of_int_exn 31 |> String.of_char

let with_manual f =
  let path = Stdlib.Filename.temp_file "texiq-integration" ".info" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        path
        ~data:
          ("fixture preamble\n"
           ^ us
           ^ "\nFile: fixture.info,  Node: Top,  Next: Child,  Up: (dir)\n"
           ^ "Fixture top.\n\n* Menu:\n* Child:: Details.\n"
           ^ us
           ^ "\nFile: fixture.info,  Node: Child,  Prev: Top,  Up: Top\n"
           ^ "A deterministic integration needle.\n");
      f path)
    ~finally:(fun () -> if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path)
;;

let request path query =
  Texiq.Engine.
    { scope = Some path
    ; query = Some query
    ; directories = []
    ; emacs = false
    ; strict = false
    ; format = Texiq.Render.Text
    ; raw_output = false
    ; max_results = Some 50
    }
;;

let%expect_test "manual discover narrow extract workflow" =
  with_manual (fun path ->
    let nodes = Texiq.Engine.execute (request path ".nodes | map(.name)") in
    printf "exit=%d\n%s\n" nodes.exit_status (Option.value_exn nodes.stdout);
    let text = Texiq.Engine.execute (request path ".node(\"Child\") | .text") in
    printf "exit=%d\n%s\n" text.exit_status (Option.value_exn text.stdout));
  [%expect
    {|
    exit=0
    - Top
    - Child
    exit=0
    A deterministic integration needle.
    |}]
;;

let%expect_test "query failure is classified and actionable" =
  with_manual (fun path ->
    let outcome = Texiq.Engine.execute (request path ".node(\"Missing\") | .text") in
    printf "exit=%d\n" outcome.exit_status;
    printf
      "has-code=%b\nhas-hint=%b\n"
      (List.exists outcome.stderr ~f:(String.is_substring ~substring:"E_NODE_NOT_FOUND"))
      (List.exists
         outcome.stderr
         ~f:(String.is_substring ~substring:".nodes | map(.name)")));
  [%expect
    {|
    exit=1
    has-code=true
    has-hint=true
    |}]
;;

let%expect_test "malformed input corpus never escapes the typed parser boundary" =
  let random = Random.State.make [| 0x746578; 0x6971 |] in
  for case = 0 to 199 do
    let length = Random.State.int random 512 in
    let contents =
      String.init length ~f:(fun _ -> Char.of_int_exn (Random.State.int random 128))
    in
    let source =
      Texiq.Source.
        { manual = Texiq.Info_id.Manual.of_string_exn "fuzz"
        ; main_path = sprintf "fuzz-%d.info" case
        ; parts = [ Part.{ path = "fuzz.info"; contents; logical_offset = 0 } ]
        }
    in
    ignore
      (Texiq.Info_parser.parse source
       : (Texiq.Manual.t, Texiq.Info_parser.error) Result.t)
  done;
  print_endline "cases=200 escaped_exceptions=0";
  [%expect {| cases=200 escaped_exceptions=0 |}]
;;

let%expect_test "strict mode turns recovered tag mismatch into exit 3" =
  let path = Stdlib.Filename.temp_file "texiq-strict" ".info" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        path
        ~data:
          (us
           ^ "\nFile: strict.info, Node: Top, Up: (dir)\nBody.\n"
           ^ us
           ^ "\nTag Table:\nNode: Top\127999\n"
           ^ us
           ^ "\nEnd Tag Table\n");
      let outcome =
        Texiq.Engine.execute { (request path ".summary") with strict = true }
      in
      printf
        "exit=%d warning=%b\n"
        outcome.exit_status
        (List.exists outcome.stderr ~f:(String.is_substring ~substring:"Offset_mismatch")))
    ~finally:(fun () -> if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path);
  [%expect {| exit=3 warning=true |}]
;;

let%expect_test "global catalog search scans registered manuals in stable order" =
  let directory = Core_unix.mkdtemp "/tmp/texiq-catalog-XXXXXX" in
  let paths = List.map [ "dir"; "one.info"; "two.info" ] ~f:(Filename.concat directory) in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        (List.nth_exn paths 0)
        ~data:
          "File: dir, Node: Top\n\n\
           * Menu:\n\n\
           Tests\n\
           * Two: (two). Second.\n\
           * One: (one). First.\n";
      List.iteri [ "one"; "two" ] ~f:(fun index name ->
        Out_channel.write_all
          (List.nth_exn paths (index + 1))
          ~data:
            (us
             ^ sprintf "\nFile: %s.info, Node: Top, Up: (dir)\n" name
             ^ sprintf "unique-global-needle in %s\n" name));
      let outcome =
        Texiq.Engine.execute
          { scope = Some "dir"
          ; query = Some ".search(\"unique-global-needle\") | map(.manual)"
          ; directories = [ directory ]
          ; emacs = false
          ; strict = false
          ; format = Texiq.Render.Text
          ; raw_output = false
          ; max_results = Some 50
          }
      in
      printf "exit=%d\n%s\n" outcome.exit_status (Option.value_exn outcome.stdout))
    ~finally:(fun () ->
      List.iter paths ~f:(fun path ->
        if Stdlib.Sys.file_exists path then Stdlib.Sys.remove path);
      Core_unix.rmdir directory);
  [%expect
    {|
    exit=0
    - one
    - two
    |}]
;;

let%expect_test "default surfaces expose catalog entries and a manual Top menu" =
  let directory = Core_unix.mkdtemp "/tmp/texiq-default-XXXXXX" in
  let dir_path = Filename.concat directory "dir" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        dir_path
        ~data:"File: dir, Node: Top\n\n* Menu:\n\nTests\n* Fixture: (fixture). Demo.\n";
      let catalog =
        Texiq.Engine.execute
          { scope = Some "dir"
          ; query = None
          ; directories = [ directory ]
          ; emacs = false
          ; strict = false
          ; format = Texiq.Render.Text
          ; raw_output = false
          ; max_results = Some 50
          }
      in
      printf
        "catalog-entry=%b\n"
        (Option.value_exn catalog.stdout
         |> String.is_substring ~substring:"manual=fixture");
      with_manual (fun path ->
        let manual =
          Texiq.Engine.execute { (request path ".summary") with query = None }
        in
        printf
          "manual-menu=%b\n"
          (Option.value_exn manual.stdout |> String.is_substring ~substring:"label=Child")))
    ~finally:(fun () ->
      if Stdlib.Sys.file_exists dir_path then Stdlib.Sys.remove dir_path;
      Core_unix.rmdir directory);
  [%expect
    {|
    catalog-entry=true
    manual-menu=true
    |}]
;;

let%expect_test "strict catalog resolution failures keep exit class 2" =
  let directory = Core_unix.mkdtemp "/tmp/texiq-strict-catalog-XXXXXX" in
  let dir_path = Filename.concat directory "dir" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        dir_path
        ~data:"File: dir, Node: Top\n\n* Menu:\n\nTests\n* Fixture: (fixture). Demo.\n";
      let outcome =
        Texiq.Engine.execute
          { scope = Some "dir"
          ; query = Some ".summary"
          ; directories = [ "/definitely/not/a/texiq/info/path"; directory ]
          ; emacs = false
          ; strict = true
          ; format = Texiq.Render.Text
          ; raw_output = false
          ; max_results = Some 50
          }
      in
      printf
        "exit=%d has-hint=%b\n"
        outcome.exit_status
        (List.exists outcome.stderr ~f:(String.is_substring ~substring:"Hint:")))
    ~finally:(fun () ->
      if Stdlib.Sys.file_exists dir_path then Stdlib.Sys.remove dir_path;
      Core_unix.rmdir directory);
  [%expect {| exit=2 has-hint=true |}]
;;

let rec rm_rf path =
  if Stdlib.Sys.file_exists path
  then (
    let is_dir =
      try
        let stats = Core_unix.lstat path in
        Poly.equal stats.st_kind Core_unix.S_DIR
      with
      | _ -> false
    in
    if is_dir
    then (
      Stdlib.Sys.readdir path
      |> Array.iter ~f:(fun entry -> rm_rf (Filename.concat path entry));
      Core_unix.rmdir path)
    else Stdlib.Sys.remove path)
;;

let%expect_test "checked-in nonsplit and split fixtures parse and query cleanly" =
  let work = Core_unix.mkdtemp "/tmp/texiq-fixtures-XXXXXX" in
  let materialize name dst_name =
    let raw = In_channel.read_all (Filename.concat "fixtures" name) in
    let data = String.substr_replace_all raw ~pattern:"{{US}}" ~with_:us in
    let dst = Filename.concat work dst_name in
    Out_channel.write_all dst ~data;
    dst
  in
  Exn.protect
    ~f:(fun () ->
      let nonsplit = materialize "info_nonsplit.info.in" "sample.info" in
      let split_main = materialize "info_split_main.info.in" "split.info" in
      ignore (materialize "info_split_part.info.in" "info_split_part.info" : string);
      let r1 =
        Texiq.Engine.execute (request nonsplit ".search(\"needle\") | map(.node)")
      in
      let r2 = Texiq.Engine.execute (request split_main ".node(\"Top\") | .text") in
      printf "nonsplit-exit=%d\n%s\n" r1.exit_status (Option.value_exn r1.stdout);
      printf "split-exit=%d\n%s\n" r2.exit_status (Option.value_exn r2.stdout))
    ~finally:(fun () -> rm_rf work);
  [%expect
    {|
    nonsplit-exit=0
    - First
    split-exit=0
    Split fixture body.
    |}]
;;

let with_infopath value f =
  let previous = Stdlib.Sys.getenv_opt "INFOPATH" in
  Exn.protect
    ~f:(fun () ->
      Core_unix.putenv ~key:"INFOPATH" ~data:value;
      f ())
    ~finally:(fun () ->
      match previous with
      | Some old -> Core_unix.putenv ~key:"INFOPATH" ~data:old
      | None -> Core_unix.unsetenv "INFOPATH")
;;

let%expect_test "global search preserves precedence rank, subdir IDs, and realpath dedup" =
  let work = Core_unix.mkdtemp "/tmp/texiq-global-prec-XXXXXX" in
  let dir0 = Filename.concat work "dir0" in
  let dir0_sub = Filename.concat dir0 "emacs-29" in
  let dir1 = Filename.concat work "dir1" in
  Exn.protect
    ~f:(fun () ->
      Core_unix.mkdir dir0;
      Core_unix.mkdir dir0_sub;
      Core_unix.mkdir dir1;
      Out_channel.write_all
        (Filename.concat dir0 "dir")
        ~data:
          "File: dir, Node: Top\n\n\
           * Menu:\n\n\
           High\n\
           * Zebra Info: (emacs-29/zebra.info). Higher precedence.\n\
           * Zebra Bare: (emacs-29/zebra). Same realpath.\n\
           * Bad Path: (./evil). Must not escape.\n";
      Out_channel.write_all
        (Filename.concat dir0_sub "zebra.info")
        ~data:(us ^ "\nFile: zebra.info, Node: Top, Up: (dir)\nshared-needle in zebra\n");
      Out_channel.write_all
        (Filename.concat dir1 "dir")
        ~data:
          "File: dir, Node: Top\n\n* Menu:\n\nLow\n* Alpha: (alpha). Lower precedence.\n";
      Out_channel.write_all
        (Filename.concat dir1 "alpha.info")
        ~data:(us ^ "\nFile: alpha.info, Node: Top, Up: (dir)\nshared-needle in alpha\n");
      with_infopath dir1 (fun () ->
        let outcome =
          Texiq.Engine.execute
            { scope = Some "dir"
            ; query = Some ".search(\"shared-needle\") | map(.manual)"
            ; directories = [ dir0; dir1 ]
            ; emacs = false
            ; strict = false
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            }
        in
        printf
          "exit=%d warnings=%d\n%s\n"
          outcome.exit_status
          (List.length outcome.stderr)
          (Option.value_exn outcome.stdout);
        let strict_outcome =
          Texiq.Engine.execute
            { scope = Some "dir"
            ; query = Some ".search(\"shared-needle\")"
            ; directories = [ dir0; dir1 ]
            ; emacs = false
            ; strict = true
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            }
        in
        printf "strict-resolution-exit=%d\n" strict_outcome.exit_status))
    ~finally:(fun () -> rm_rf work);
  [%expect
    {|
    exit=0 warnings=1
    - zebra
    - alpha
    strict-resolution-exit=2
    |}]
;;

let%expect_test "500-node synthetic manual and large catalog obey default output caps" =
  let work = Core_unix.mkdtemp "/tmp/texiq-500nodes-XXXXXX" in
  let manual_path = Filename.concat work "big.info" in
  let cat_dir = Filename.concat work "cat" in
  Exn.protect
    ~f:(fun () ->
      let buf = Buffer.create 65536 in
      Buffer.add_string
        buf
        (us ^ "\nFile: big.info, Node: Top, Up: (dir)\nBig top.\n\n* Menu:\n");
      for i = 1 to 499 do
        Buffer.add_string buf (sprintf "* Node %d:: Chapter %d.\n" i i)
      done;
      for i = 1 to 499 do
        Buffer.add_string
          buf
          (sprintf
             "%s\nFile: big.info, Node: Node %d, Up: Top\nBody %d %s\n"
             us
             i
             i
             (if i = 1 then String.make 2000 'x' else "short"))
      done;
      Out_channel.write_all manual_path ~data:(Buffer.contents buf);
      let tree_capped = Texiq.Engine.execute (request manual_path ".tree") in
      let tree_out = Option.value_exn tree_capped.stdout in
      printf
        "tree-capped: exit=%d total500=%b ret50=%b trunc=%b hint=%b\n"
        tree_capped.exit_status
        (String.is_substring tree_out ~substring:"matched_total=500")
        (String.is_substring tree_out ~substring:"returned=50")
        (String.is_substring tree_out ~substring:"truncated=true")
        (String.is_substring tree_out ~substring:"Hint:");
      let tree_all =
        Texiq.Engine.execute { (request manual_path ".tree") with max_results = None }
      in
      let tree_all_out = Option.value_exn tree_all.stdout in
      printf
        "tree-all: exit=%d has499=%b trunc=%b\n"
        tree_all.exit_status
        (String.is_substring tree_all_out ~substring:"name=Node 499")
        (String.is_substring tree_all_out ~substring:"truncated=true");
      let summary_default =
        Texiq.Engine.execute { (request manual_path ".summary") with query = None }
      in
      let summary_out = Option.value_exn summary_default.stdout in
      printf
        "initial-capped: exit=%d tree-trunc=%b menu-trunc=%b\n"
        summary_default.exit_status
        (String.is_substring summary_out ~substring:"tree_truncated=true")
        (String.is_substring summary_out ~substring:"menu_truncated=true");
      let wide_regex =
        Texiq.Engine.execute
          { (request manual_path ".search(\"/x+/\")") with format = Texiq.Render.Json }
      in
      let wide_out = Option.value_exn wide_regex.stdout in
      printf
        "wide-regex-bounded: exit=%d len-lt-1500=%b\n"
        wide_regex.exit_status
        (String.length wide_out < 1500);
      Core_unix.mkdir cat_dir;
      let dir_buf = Buffer.create 4096 in
      Buffer.add_string dir_buf "File: dir, Node: Top\n\n* Menu:\n";
      for c = 1 to 5 do
        Buffer.add_string dir_buf (sprintf "\nCategory %d\n" c);
        for e = 1 to 30 do
          Buffer.add_string
            dir_buf
            (sprintf "* Item %d-%d: (man-%d-%d). Description.\n" c e c e)
        done
      done;
      Out_channel.write_all
        (Filename.concat cat_dir "dir")
        ~data:(Buffer.contents dir_buf);
      with_infopath cat_dir (fun () ->
        let cat_outcome =
          Texiq.Engine.execute
            { scope = Some "dir"
            ; query = Some ".categories"
            ; directories = [ cat_dir ]
            ; emacs = false
            ; strict = false
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            }
        in
        let cat_out = Option.value_exn cat_outcome.stdout in
        printf
          "categories-capped: exit=%d ret50=%b trunc=%b hint=%b\n"
          cat_outcome.exit_status
          (String.is_substring cat_out ~substring:"returned=50")
          (String.is_substring cat_out ~substring:"truncated=true")
          (String.is_substring cat_out ~substring:"Hint:")))
    ~finally:(fun () -> rm_rf work);
  [%expect
    {|
    tree-capped: exit=0 total500=true ret50=true trunc=true hint=true
    tree-all: exit=0 has499=true trunc=false
    initial-capped: exit=0 tree-trunc=true menu-trunc=true
    wide-regex-bounded: exit=0 len-lt-1500=true
    categories-capped: exit=0 ret50=true trunc=true hint=true
    |}]
;;

let%expect_test
    "typechecker and evaluator parity across scopes, indexing, and field collisions"
  =
  let work = Core_unix.mkdtemp "/tmp/texiq-parity-XXXXXX" in
  let dir_path = Filename.concat work "dir" in
  Exn.protect
    ~f:(fun () ->
      Out_channel.write_all
        dir_path
        ~data:
          "File: dir, Node: Top\n\n\
           * Menu:\n\n\
           FirstCat\n\
           * One: (one). First.\n\n\
           SecondCat\n\
           * Two: (two). Second.\n";
      let run_cat query =
        with_infopath work (fun () ->
          Texiq.Engine.execute
            { scope = Some "dir"
            ; query = Some query
            ; directories = [ work ]
            ; emacs = false
            ; strict = false
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            })
      in
      let cat_entries = run_cat ".categories[0] | .entries | map(.manual)" in
      printf
        "cat0-entries: exit=%d out=%S\n"
        cat_entries.exit_status
        (Option.value_exn cat_entries.stdout);
      let cat_nodes = run_cat ".nodes" in
      printf
        "cat-nodes: exit=%d typecheck=%b hint=%b\n"
        cat_nodes.exit_status
        (List.exists
           cat_nodes.stderr
           ~f:(String.is_substring ~substring:"E_QUERY_TYPECHECK"))
        (List.exists cat_nodes.stderr ~f:(String.is_substring ~substring:"Hint:"));
      let cat_len = run_cat ".length" in
      printf
        "cat-length: exit=%d typecheck=%b\n"
        cat_len.exit_status
        (List.exists
           cat_len.stderr
           ~f:(String.is_substring ~substring:"E_QUERY_TYPECHECK"));
      with_manual (fun path ->
        let idx_text = Texiq.Engine.execute (request path ".nodes[0] | .text") in
        printf
          "nodes0-text: exit=%d has-top=%b\n"
          idx_text.exit_status
          (String.is_substring
             (Option.value_exn idx_text.stdout)
             ~substring:"Fixture top.");
        let sum_nodes = Texiq.Engine.execute (request path ".summary | .nodes") in
        printf
          "summary-nodes: exit=%d out=%S\n"
          sum_nodes.exit_status
          (Option.value_exn sum_nodes.stdout);
        let man_cat = Texiq.Engine.execute (request path ".categories") in
        printf
          "man-categories: exit=%d typecheck=%b\n"
          man_cat.exit_status
          (List.exists
             man_cat.stderr
             ~f:(String.is_substring ~substring:"E_QUERY_TYPECHECK"))))
    ~finally:(fun () -> rm_rf work);
  [%expect
    {|
    cat0-entries: exit=0 out="- one"
    cat-nodes: exit=1 typecheck=true hint=true
    cat-length: exit=1 typecheck=true
    nodes0-text: exit=0 has-top=true
    summary-nodes: exit=0 out="2"
    man-categories: exit=1 typecheck=true
    |}]
;;

let%expect_test
    "strict Latin-1 non-ASCII Tag Table succeeds and failure domains stay distinct"
  =
  let work = Core_unix.mkdtemp "/tmp/texiq-domains-XXXXXX" in
  let latin1_path = Filename.concat work "latin1.info" in
  let bad_gz = Filename.concat work "corrupt.info.gz" in
  let bad_indirect = Filename.concat work "escape.info" in
  let parse_err_dir = Filename.concat work "parse_dir" in
  Exn.protect
    ~f:(fun () ->
      let preamble = "Local Variables:\ncoding: latin-1\nEnd:\n" in
      let top_start = String.length preamble in
      let top_node =
        us ^ "\nFile: latin1.info, Node: Top, Next: Caf\233, Up: (dir)\nTop.\n"
      in
      let cafe_start = top_start + String.length top_node in
      let cafe_node =
        us ^ "\nFile: latin1.info, Node: Caf\233, Prev: Top, Up: Top\nCaf\233 body.\n"
      in
      Out_channel.write_all
        latin1_path
        ~data:
          (preamble
           ^ top_node
           ^ cafe_node
           ^ sprintf
               "%s\nTag Table:\nNode: Top\127%d\nNode: Caf\233\127%d\n%s\nEnd Tag Table\n"
               us
               top_start
               cafe_start
               us);
      let latin1_out =
        Texiq.Engine.execute
          { (request latin1_path ".node(\"Café\") | .text") with strict = true }
      in
      printf
        "latin1-strict: exit=%d out=%s\n"
        latin1_out.exit_status
        (Option.value_exn latin1_out.stdout);
      Out_channel.write_all bad_gz ~data:"not-a-gzip-stream";
      let gz_out = Texiq.Engine.execute (request bad_gz ".summary") in
      printf
        "bad-gz: exit=%d code=%b hint=%b\n"
        gz_out.exit_status
        (List.exists gz_out.stderr ~f:(String.is_substring ~substring:"E_IO_ERROR"))
        (List.exists gz_out.stderr ~f:(String.is_substring ~substring:"Hint:"));
      Out_channel.write_all
        bad_indirect
        ~data:"Indirect:\n../secret.info: 100\nTag Table:\n";
      let ind_out = Texiq.Engine.execute (request bad_indirect ".summary") in
      printf
        "bad-indirect: exit=%d code=%b\n"
        ind_out.exit_status
        (List.exists ind_out.stderr ~f:(String.is_substring ~substring:"E_INFO_PARSE"));
      let many_dirs = List.init 10 ~f:(fun i -> sprintf "/nonexistent/texiq-dir-%d" i) in
      let missing_out =
        with_infopath (List.hd_exn many_dirs) (fun () ->
          Texiq.Engine.execute
            { scope = Some "missing_manual"
            ; query = Some ".summary"
            ; directories = many_dirs
            ; emacs = false
            ; strict = false
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            })
      in
      printf
        "not-found-capped: exit=%d code=%b capped=%b\n"
        missing_out.exit_status
        (List.exists
           missing_out.stderr
           ~f:(String.is_substring ~substring:"E_MANUAL_RESOLVE"))
        (List.exists missing_out.stderr ~f:(String.is_substring ~substring:"(+72 more)"));
      with_manual (fun path ->
        let typo = Texiq.Engine.execute (request path ".node(\"Chlid\") | .text") in
        printf
          "node-suggestion: exit=%d suggests-child=%b\n"
          typo.exit_status
          (List.exists
             typo.stderr
             ~f:(String.is_substring ~substring:"did you mean \"Child\""));
        let bad_re = Texiq.Engine.execute (request path ".search(\"/(unclosed/\")") in
        printf
          "re2-error: exit=%d code=%b hint=%b\n"
          bad_re.exit_status
          (List.exists
             bad_re.stderr
             ~f:(String.is_substring ~substring:"E_SEARCH_PATTERN"))
          (List.exists bad_re.stderr ~f:(String.is_substring ~substring:"Hint:")));
      Core_unix.mkdir parse_err_dir;
      Out_channel.write_all
        (Filename.concat parse_err_dir "dir")
        ~data:"File: dir, Node: Top\n\n* Menu:\n\nTests\n* Bad: (bad). Bad tag.\n";
      Out_channel.write_all
        (Filename.concat parse_err_dir "bad.info")
        ~data:
          (us
           ^ "\nFile: bad.info, Node: Top, Up: (dir)\nneedle\n"
           ^ us
           ^ "\nTag Table:\nNode: Top\127999\n"
           ^ us
           ^ "\nEnd Tag Table\n");
      let strict_parse =
        with_infopath parse_err_dir (fun () ->
          Texiq.Engine.execute
            { scope = Some "dir"
            ; query = Some ".search(\"needle\")"
            ; directories = [ parse_err_dir ]
            ; emacs = false
            ; strict = true
            ; format = Texiq.Render.Text
            ; raw_output = false
            ; max_results = Some 50
            })
      in
      printf "strict-parse-search-exit=%d\n" strict_parse.exit_status)
    ~finally:(fun () -> rm_rf work);
  [%expect
    {|
    latin1-strict: exit=0 out=Café body.
    bad-gz: exit=2 code=true hint=true
    bad-indirect: exit=3 code=true
    not-found-capped: exit=2 code=true capped=true
    node-suggestion: exit=1 suggests-child=true
    re2-error: exit=1 code=true hint=true
    strict-parse-search-exit=3
    |}]
;;
