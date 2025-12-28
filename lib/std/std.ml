module Buf_read_ext = Buf_read_ext
module Byte_array = Byte_array
module Eio_ext = Eio_ext
module Fmt_ext = Fmt_ext
module Iarray_ext = Iarray_ext
module Int_ext = Int_ext
module Map_ext = Map_ext
module Result_ext = Result_ext

type never = |

let ( = ) : never -> never -> bool = fun a b -> match (a, b) with _ -> .
