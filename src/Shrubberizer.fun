functor Shrubberizer
  (Lex: ITERATOR_BASIS where type elem = Token.t * Token.pos): ITERATOR_BASIS =
struct
  structure D = Document

  type elem = D.group
  type state = Lex.state

  fun |> (x, f) = f x
  infix |>

  open Token

  val anyLine = Option.valOf Int.maxInt

  fun group indent strm =
    let
      fun parens acc strm =
        case Lex.next strm of
          SOME ((RParen, {col, line}), strm) => (D.Wrapped (rev acc), (strm, line))
        | _ =>
          case group indent strm of
            NONE => raise Fail "maybe indentation, maybe unfinished param"
          | SOME (g, strm) =>
            (case Lex.next strm of
              SOME ((Comma, _), strm) => parens (g :: acc) strm
            | _ => raise Fail "missing comma")

      fun block indent acc strm =
        case group indent strm of
          SOME (g, strm) => block indent (g :: acc) strm
        | NONE => (D.Block (rev acc), (strm, anyLine))

      fun loop acc (strm, line) =
        case Lex.next strm of
          NONE => SOME (D.Group (rev acc), strm)
        | SOME ((tok, {line = currentLine, col}), strm') =>
          if line < currentLine then SOME (D.Group (rev acc), strm)
          else
            case tok of
              Number n => loop (D.Atom (D.Number n) :: acc) (strm', currentLine)
            | Ident id => loop (D.Atom (D.Ident id) :: acc) (strm', currentLine)
            | Op operator => loop (D.Atom (D.Op operator) :: acc) (strm', currentLine)
            | LParen =>
              let val (ps, newState) = parens [] strm'
              in loop (ps :: acc) newState
              end
            | Colon =>
              let val (blk, newState) = block indent [] strm'
              in loop (blk :: acc) newState
              end
    in
      case Lex.next strm of
        NONE => NONE
      | SOME ((tok, {line, col}), _) =>
        if col < indent then NONE
        else loop [] (strm, line)
    end

  val next = group 0
end
