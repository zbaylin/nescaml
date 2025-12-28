val opaque : 'a Fmt.t
val iarray : ?sep:unit Fmt.t -> 'a Fmt.t -> 'a iarray Fmt.t
val surround : string -> string -> 'a Fmt.t -> 'a Fmt.t
val char_bitmap : zero:unit Fmt.t -> one:unit Fmt.t -> char Fmt.t
val char_binary : ?prefix:bool -> unit -> char Fmt.t

module Dump : sig
  val iarray : 'a Fmt.t -> 'a iarray Fmt.t
end
