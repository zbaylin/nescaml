let bit_is_set i b =
  let m = 1 lsl b in
  not @@ Int.equal (m land i) 0
