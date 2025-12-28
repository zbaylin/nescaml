let equal_array ~equal ia a =
  let len0 = Array.length a in
  let len1 = Iarray.length ia in
  let rec helper i =
    Int.equal i len0
    ||
    let e0 = Array.get a i in
    let e1 = Iarray.get ia i in
    equal e0 e1 && helper (i + 1)
  in
  Int.equal len0 len1 && helper 0

let get_opt ia i = try Some (Iarray.get ia i) with Invalid_argument _ -> None
