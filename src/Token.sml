structure Token =
struct
  datatype t =
    LParen
  | RParen
  | Colon
  | Bar
  | Comma
  | Semicolon
  | Number of string
  | Ident of string

  type pos = {col: int, line: int}

  val toString =
    fn LParen => "("
     | RParen => ")"
     | Colon => ":"
     | Bar => "|"
     | Comma => ","
     | Semicolon => ";"
     | Number n => n
     | Ident s => s
end
