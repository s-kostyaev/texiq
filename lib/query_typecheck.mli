open! Core

type scope =
  | Catalog
  | Manual
[@@deriving sexp_of, compare, equal]

module Selector : sig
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

  val all : spec list
  val find : string -> spec option
  val find_in_scope : scope:scope -> string -> spec option
  val names_for_scope : scope -> string list
end

val check : scope:scope -> Query_ast.t -> (unit, string) Result.t
