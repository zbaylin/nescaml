module type KEY = sig
  include Map.OrderedType

  val pp_dump : t Fmt.t
end

module type S = sig
  include Map.S

  val pp_dump : 'a Fmt.t -> 'a t Fmt.t
end

module Make (K : KEY) = struct
  include Map.Make (K)

  let pp_dump value fmt t =
    Fmt.box ~indent:2
      (Fmt_ext.surround "{ " " }"
      @@ Fmt.vbox
           (Fmt.iter ~sep:(Fmt.any ";@,")
              (fun f -> iter (fun k v -> f (k, v)))
              (fun fmt (k, v) ->
                Fmt.pf fmt "@[<1>%a =>@ %a@]" K.pp_dump k value v)))
      fmt t
end

module String_map = Make (struct
  include String

  let pp_dump = Fmt.Dump.string
end)
