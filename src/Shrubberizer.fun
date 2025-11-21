functor Shrubberizer
  (Lex: ITERATOR_BASIS where type elem = Token.t * Token.pos): ITERATOR_BASIS =
struct
  structure D = Document

  type elem = D.group
  type state = Lex.state

  open Token

  val anyLine = Option.valOf Int.maxInt
  val anyIndent = 0
  val anyOpIndent = 0

  fun parens indent acc strm = 
    case Lex.next strm of
      SOME ((Comma, _), strm) => raise Fail "misplaced comma"
    | SOME ((RParen, {col, line}), strm) => (D.Wrapped (rev acc), (strm, line))
    | _ =>
      case group indent strm of
        NONE => raise Fail "unfinished parenthesis"
      | SOME (g, strm) =>
        (case Lex.next strm of
          SOME ((Comma, _), strm) => parens indent (g :: acc) strm
        | SOME ((RParen, {col, line}), strm) => (D.Wrapped (rev (g :: acc)), (strm, line))
        | _ => raise Fail "missing comma")

  and block indent acc strm =
    case group indent strm of
      SOME (g, strm) => block indent (g :: acc) strm
    | NONE => (D.Block (rev acc), (strm, anyLine))

  and group indent strm =
    let
      fun validOpIndent (opIndent, indent, col) = 
        indent < col andalso (opIndent = col orelse opIndent = anyOpIndent)

      fun loop opIndent (acc, strm, line) =
        case Lex.next strm of
          NONE => (D.Group (rev acc), strm)
        | SOME ((tok, {line = currentLine, col}), strm') =>
          if line < currentLine then
            case (tok, validOpIndent (opIndent, indent, col)) of
              (Op opr, true) => loop col (D.Atom (D.Op opr) :: acc, strm', currentLine)
            | _ => (D.Group (rev acc), strm)
          else
            case tok of
              Op opr => loop opIndent (D.Atom (D.Op opr) :: acc, strm', currentLine)
            | Number n => loop opIndent (D.Atom (D.Number n) :: acc, strm', currentLine)
            | Ident id => loop opIndent (D.Atom (D.Ident id) :: acc, strm', currentLine)
            | LParen =>
              let val (ps, (strm, line)) = parens indent [] strm'
              in loop opIndent (ps :: acc, strm, line)
              end
            | Colon =>
              let val (blk, (strm, line)) = block indent [] strm'
              in loop opIndent (blk :: acc, strm, line)
              end
            | _ => (D.Group (rev acc), strm)
    in
      case Lex.next strm of
        NONE => NONE
      | SOME ((tok, {line, col}), _) =>
        if col < indent then NONE
        else SOME (loop anyOpIndent ([], strm, line))
    end

  val next = group anyIndent
end
