functor Shrubberizer
  (Lex: ITERATOR_BASIS where type elem = Token.t * Token.pos): ITERATOR_BASIS =
struct
  structure D = Document
  type ctx = {line: int, indent: int}

  type elem = D.group
  type state = Lex.state * ctx

  fun |> (x, f) = f x
  infix |>

  open Token

  val newCtx = {line = ~1, indent = 0}

  fun groupSeq (strm, state)  =
    let
      fun loop acc strm =
        case inlineGroup (strm, state) of
          SOME (g, (strm, _)) => loop (g :: acc) strm
        | NONE =>
          if List.null acc then NONE
          else SOME (rev acc, state)
    in
      loop [] strm
    end

  and inlineGroup state =
    let
      fun loop acc (strm, pos as {line = myLine, indent}) =
        case Lex.next strm of
          NONE =>
          if List.null acc then NONE
          else SOME (D.Group (rev acc), (strm, pos))
        | SOME ((tok, {col, line}), strm') => 
          let
            val isMyLine = myLine = ~1 orelse myLine = line
            val isMyLevel = indent = col
            val state: state = (strm', {indent = col, line = line})
          in
            if isMyLine orelse isMyLevel then
              case tok of
                Number n => loop (D.Atom (D.Number n) :: acc) state
              | Ident id => loop (D.Atom (D.Ident id) :: acc) state
              | LParen =>
                let val (inner, line, strm) = parens state
                in
                  loop (inner :: acc) (strm, {line = line, indent = indent})
                end
              | Colon =>
                let val (block, newState) = block state
                in
                  loop (block :: acc) newState
                end
            else
              if List.null acc then NONE
              else SOME (D.Group (rev acc), (strm, pos))
          end
    in
      loop [] state
    end

  and block (strm, {indent, line = startLine}) =
    case Lex.next strm of
      NONE => (D.Block [], (strm, {indent = indent, line = startLine}))
    | SOME ((t, {col, line}), strm') =>
      let
        val newPos =
          if line = startLine then {indent = col, line = line}
          else {indent = col, line = line}
        val state = (strm, newPos)
      in
        case groupSeq state of
          SOME (gseq, newState) => (D.Block gseq, newState)
        | NONE => (D.Block [], state)
      end

  and parens (strm, _) =
    let
      fun loop acc strm =
        case Lex.next strm of
          SOME ((RParen, {col, line}), strm) => (D.Wrapped (rev acc), line, strm)
        | _ =>
          let
            val (g, (strm, _)) = Option.valOf (inlineGroup (strm, newCtx))
          in
            case Lex.next strm of
              SOME ((Comma, _), strm) => loop (g :: acc) strm
            | _ => raise Fail "Missing comma between new groups"
          end
    in
      loop [] strm
    end

  val next = inlineGroup
end
