signature ITERATOR_BASIS =
sig
  type elem
  type state
  val next: state -> (elem * state) option 
end
