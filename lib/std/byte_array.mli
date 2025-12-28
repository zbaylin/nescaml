type t

val make : int -> t
val init : int -> (int -> char) -> t
val read_file : Eio.File.ro_ty Eio.File.ro -> t
val length : t -> int
val sub : t -> int -> int -> t
val get : t -> int -> char
val to_array : t -> char array
val to_buf_read : t -> Eio.Buf_read.t

module Dim_2 : sig
  type dim1 = t
  type t

  val width : t -> int
  val height : t -> int
  val get : t -> int -> int -> char
  val of_dim1 : width:int -> height:int -> dim1 -> t
end
