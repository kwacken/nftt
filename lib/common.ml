module type Showable = sig
  type t
  val show : t -> string
end
