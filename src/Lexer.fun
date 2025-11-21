functor Lexer(Chars: ITERATOR_BASIS where type elem = char) : ITERATOR_BASIS =
struct
  type pos = {line: int, col: int}

  type elem = Token.t * pos
  type state = Chars.state * pos

  val splitl = StringCvt.splitl

  fun isIdent #"_" = true
    | isIdent c    = Char.isAlphaNum c

  fun isNum #"_"   = true
    | isNum c      = Char.isDigit c

  fun next (strm, pos as {line, col}) =
    let
      val nextLine = {line = line + 1, col = 0}
      val nextCol = {line = line, col = col + 1}
      fun incCol s = {line = line, col = col + String.size s}

      fun emit (token, strm, nextPos) =
        SOME ((token, pos), (strm, nextPos))
    in
      case Chars.next strm of
        NONE => NONE
      | SOME (#"(", strm) => emit (Token.LParen, strm, nextCol)
      | SOME (#")", strm) => emit (Token.RParen, strm, nextCol)
      | SOME (#"|", strm) => emit (Token.Bar, strm, nextCol)
      | SOME (#",", strm) => emit (Token.Comma, strm, nextCol)
      | SOME (#";", strm) => emit (Token.Semicolon, strm, nextCol)
      | SOME (#"\n", strm) => next (strm, nextLine)
      | SOME (#"\r", strm) =>
        (case Chars.next strm of
          SOME (#"\n", strm') => next (strm', nextLine)
        | _ => next (strm, nextLine))
      | SOME (#":", strm') =>
        (case splitl (fn c => c = #":") Chars.next strm of
          (":", _) => emit (Token.Colon, strm', nextCol)
        | (many, strm) => emit (Token.Op many, strm, incCol many))
      | SOME (c, strm') =>
        if Char.isSpace c then next (strm', nextCol)
        else if Char.isAlpha c orelse c = #"_" then
          let val (id, strm) = splitl isIdent Chars.next strm
          in emit (Token.Ident id, strm, incCol id)
          end
        else if Char.isPunct c then
          let val (operator, strm) = splitl Char.isPunct Chars.next strm
          in
            case String.sub (operator, String.size operator - 1) of
              #":" => raise Fail "unimplemented op with colon end"
            | _ => emit (Token.Op operator, strm, incCol operator)
          end
        else if Char.isDigit c then
          let val (n, strm) = splitl isNum Chars.next strm
          in emit (Token.Number n, strm, incCol n)
          end
        else
          raise Fail "unexpected"
    end
end
