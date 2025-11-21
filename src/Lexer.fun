functor Lexer(Chars: ITERATOR_BASIS where type elem = char) : ITERATOR_BASIS =
struct
  type pos = {line: int, col: int}

  type elem = Token.t * pos
  type state = Chars.state * pos

  fun next (strm, pos as {line, col}) =
    let
      val nextLine = {line = line + 1, col = 0}
      val nextCol = {line = line, col = col + 1}
      val splitl = StringCvt.splitl
    in
      case Chars.next strm of
        NONE => NONE
      | SOME (#"\n", strm) => next (strm, nextLine)
      | SOME (#"(", strm) => SOME ((Token.LParen, pos), (strm, nextCol))
      | SOME (#")", strm) => SOME ((Token.RParen, pos), (strm, nextCol))
      | SOME (#"|", strm) => SOME ((Token.Bar, pos), (strm, nextCol))
      | SOME (#":", strm) => SOME ((Token.Colon, pos), (strm, nextCol))
      | SOME (#",", strm) => SOME ((Token.Comma, pos), (strm, nextCol))
      | SOME (#";", strm) => SOME ((Token.Semicolon, pos), (strm, nextCol))
      | SOME (#"\r", strm) =>
        (case Chars.next strm of
          SOME (#"\n", strm') => next (strm', nextLine)
        | _ => next (strm, nextLine))
      | SOME (c, strm') =>
        if Char.isAlpha c orelse c = #"_" then
          let
            val (id, strm) =
              splitl (fn c => Char.isAlphaNum c orelse c = #"_") Chars.next strm
          in
            SOME ((Token.Ident id, pos), (strm, {line = line, col = col + String.size id}))
          end
        else if Char.isDigit c then
          let
            val (n, strm) = splitl Char.isDigit Chars.next strm
          in
            SOME ((Token.Number n, pos), (strm, {line = line, col = col + String.size n}))
          end
        else if Char.isSpace c then
          next (strm', {line = line, col = col + 1})
        else
          raise Fail "unexpected"
    end
end
