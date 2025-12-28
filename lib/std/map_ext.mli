module type KEY = sig
  include Map.OrderedType

  val pp_dump : t Fmt.t
end

module type S = sig
  include Map.S

  val pp_dump : 'a Fmt.t -> 'a t Fmt.t
end

module String_map : S with type key = string
