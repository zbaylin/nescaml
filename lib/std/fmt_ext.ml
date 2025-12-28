let opaque fmt t = Fmt.const Fmt.string "<opaque>" fmt t
let iarray ?sep pp_elt = Fmt.iter ?sep Iarray.iter pp_elt

let surround s1 s2 pp_v ppf v =
  Format.(
    pp_print_string ppf s1;
    pp_v ppf v;
    pp_print_string ppf s2)

let oxford_brackets pp_v = Fmt.box ~indent:2 (surround "[|" "|]" pp_v)

let char_bitmap ~zero ~one fmt c =
  let n = Char.code c in
  let rec helper i =
    if i < 0 then ()
    else (
      if Int.equal ((n lsr i) land 1) 0 then zero fmt () else one fmt ();
      helper (i - 1))
  in
  helper 7

let char_binary ?(prefix = false) () fmt =
  if prefix then Fmt.string fmt "0b";
  char_bitmap
    ~zero:(fun fmt () -> Fmt.char fmt '0')
    ~one:(fun fmt () -> Fmt.char fmt '1')
    fmt

module Dump = struct
  let iarray pp_elt = oxford_brackets (iarray ~sep:Fmt.semi (Fmt.box pp_elt))
end
