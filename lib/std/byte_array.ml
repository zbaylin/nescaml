type t = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

let make = Bigarray.Array1.create Bigarray.char Bigarray.c_layout
let init = Bigarray.Array1.init Bigarray.char Bigarray.c_layout
let length = Bigarray.Array1.dim

let read_file file =
  let size = Eio.File.size file |> Optint.Int63.to_int in
  let t = make size in
  let buf = Cstruct.of_bigarray t in
  let _read = Eio.Flow.read_exact file buf in
  t

let sub = Bigarray.Array1.sub
let get = Bigarray.Array1.get
let to_array t = Array.init (Bigarray.Array1.dim t) (fun i -> t.{i})
let to_buf_read t = Eio.Buf_read.of_buffer t

module Dim_2 = struct
  type dim1 = t

  type t =
    (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array2.t

  let width = Bigarray.Array2.dim2
  let height = Bigarray.Array2.dim1
  let get = Bigarray.Array2.get

  let of_dim1 ~width ~height t =
    let genarray = Bigarray.genarray_of_array1 t in
    Bigarray.reshape_2 genarray height width
end
