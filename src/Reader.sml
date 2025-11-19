structure Reader :> READER =
struct
  fun map f rdr src =
    case rdr src of
      NONE => NONE
    | SOME (v, src) => SOME (f v, src)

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
