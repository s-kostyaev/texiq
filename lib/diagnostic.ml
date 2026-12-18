open! Core

module Code = struct
  type t =
    | Usage
    | Query_parse
    | Query_typecheck
    | Query_type
    | Query_field
    | Query_function
    | Query_index
    | Query_selector
    | Query_argument
    | Query_scope
    | Search_pattern
    | Node_not_found
    | Directory_not_found
    | Dir_file_not_found
    | Catalog_empty
    | Emacs_info
    | Manual_resolve
    | Io_error
    | Limit_exceeded
    | Dir_entry_malformed
    | Info_parse
    | Info_parse_warning
    | Search_coverage
  [@@deriving compare, equal, sexp_of]

  let to_string = function
    | Usage -> "E_USAGE"
    | Query_parse -> "E_QUERY_PARSE"
    | Query_typecheck -> "E_QUERY_TYPECHECK"
    | Query_type -> "E_QUERY_TYPE"
    | Query_field -> "E_QUERY_FIELD"
    | Query_function -> "E_QUERY_FUNCTION"
    | Query_index -> "E_QUERY_INDEX"
    | Query_selector -> "E_QUERY_SELECTOR"
    | Query_argument -> "E_QUERY_ARGUMENT"
    | Query_scope -> "E_QUERY_SCOPE"
    | Search_pattern -> "E_SEARCH_PATTERN"
    | Node_not_found -> "E_NODE_NOT_FOUND"
    | Directory_not_found -> "E_DIRECTORY_NOT_FOUND"
    | Dir_file_not_found -> "E_DIR_FILE_NOT_FOUND"
    | Catalog_empty -> "E_CATALOG_EMPTY"
    | Emacs_info -> "E_EMACS_INFO"
    | Manual_resolve -> "E_MANUAL_RESOLVE"
    | Io_error -> "E_IO_ERROR"
    | Limit_exceeded -> "E_LIMIT_EXCEEDED"
    | Dir_entry_malformed -> "W_DIR_ENTRY_MALFORMED"
    | Info_parse -> "E_INFO_PARSE"
    | Info_parse_warning -> "W_INFO_PARSE"
    | Search_coverage -> "W_SEARCH_COVERAGE"
  ;;
end

module Severity = struct
  type t =
    | Warning
    | Error
  [@@deriving compare, equal, sexp_of]
end

module Exit_class = struct
  type t =
    | Usage
    | Resolution
    | Parse
  [@@deriving compare, equal, sexp_of]

  let status = function
    | Usage -> 1
    | Resolution -> 2
    | Parse -> 3
  ;;
end

type t =
  { code : Code.t
  ; severity : Severity.t
  ; exit_class : Exit_class.t
  ; message : string
  ; source : string option
  ; line : int option
  ; hint : string
  }
[@@deriving compare, equal, fields ~getters, sexp_of]

let create ~code ~severity ~exit_class ~message ?source ?line ~hint () =
  { code; severity; exit_class; message; source; line; hint }
;;

let render t =
  let level =
    match t.severity with
    | Warning -> "Warning"
    | Error -> "Error"
  in
  let location =
    match t.source, t.line with
    | None, None -> ""
    | Some source, None -> " (" ^ source ^ ")"
    | None, Some line -> sprintf " (line %d)" line
    | Some source, Some line -> sprintf " (%s:%d)" source line
  in
  sprintf "%s[%s]%s: %s\nHint: %s" level (Code.to_string t.code) location t.message t.hint
;;
