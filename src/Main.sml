structure SubstringIter =
struct
  type state = substring
  type elem = char

  val next = Substring.getc
end

structure TextStreamIter =
struct
  type state = TextIO.StreamIO.instream
  type elem = char

  val next = TextIO.StreamIO.input1
end

structure L = Lexer(TextStreamIter)
structure S = Shrubberizer(L)
fun collect strm =
  let
    val lexstrm = (strm, {line = 0, col = 0})
    val shrubstrm = (lexstrm, {line = ~1, indent = 0})
    fun loop state =
      case S.next state of
        SOME (grp, state) => (print (Document.groupToString grp ^ "\n"); loop state)
      | NONE => ()
  in
    loop shrubstrm
  end
val _ = collect (TextIO.getInstream TextIO.stdIn)
