open Eio.Buf_read

val const_array : ('a -> unit parser) -> 'a array -> unit parser
val const_iarray : ('a -> unit parser) -> 'a iarray -> unit parser

val from_init :
  (('a -> 'b) -> 'c) -> 'b Eio.Buf_read.parser -> 'c Eio.Buf_read.parser

val n : 'a parser -> int -> 'a list parser
val n_iarray : int -> 'a parser -> 'a iarray parser
val null_terminated_string : string parser
