open! Core

module Part : sig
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

val is_explicit_path : string -> bool
val canonical_path : string -> string
val resolve_explicit_path : string -> (string, error) Result.t
val resolve_info_path : directories:string list -> string -> (string, error) Result.t

val resolve_path
  :  ?allow_explicit_path:bool
  -> directories:string list
  -> string
  -> (string, error) Result.t

val load_resolved_path : ?max_bytes:int -> string -> (t, error) Result.t

val load
  :  ?max_bytes:int
  -> ?allow_explicit_path:bool
  -> directories:string list
  -> string
  -> (t, error) Result.t

val error_message : error -> string
val manual : t -> Info_id.Manual.t
val main_path : t -> string
val parts : t -> Part.t list
