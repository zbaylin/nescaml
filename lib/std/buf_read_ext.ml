let const_array parser array t = Array.iter (fun e -> parser e t) array
let const_iarray parser array t = Iarray.iter (fun e -> parser e t) array

let n parser n =
  let open Eio.Buf_read.Syntax in
  let rec helper i =
    if Int.equal i n then fun _ -> []
    else
      let* t = parser in
      let+ l = helper (i + 1) in
      t :: l
  in
  helper 0

let from_init init parser t = init (fun _ -> parser t)
let n_iarray n = from_init (Iarray.init n)

let null_terminated_string =
  let open Eio.Buf_read.Syntax in
  let* str =
    Eio.Buf_read.take_while (fun c -> not (Char.equal c (Char.chr 0)))
  in
  let+ () = Eio.Buf_read.char (Char.chr 0) in
  str
