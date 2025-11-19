signature ITERATOR =
sig
  type 'a t
  val next: 'a t -> ('a * 'a t) option

  val collect: 'a t -> 'a list
end
