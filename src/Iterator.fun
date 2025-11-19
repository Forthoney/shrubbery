functor Iterator(I: ITERATOR_BASIS) =
struct
  val next = I.next

  val collect =
    let
      fun loop acc strm =
        case I.next strm of
          SOME (el, strm) => loop (el::acc) strm
        | NONE => rev acc
    in
      loop []
    end
end
