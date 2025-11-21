structure Document =
struct
  datatype atom =
    Number of string
  | Ident of string
  | Op of string
  | Bool
  
  datatype group = Group of term list
  and term =
    Atom of atom
  | Wrapped of group list
  | Block of group list
  | Alts of group list list

  type t = group list

  fun namedStruct name elems =
    String.concatWith " " ("(" ^ name :: elems) ^ ")"

  fun groupToString (Group terms) =
    namedStruct "group" (map termToString terms)
  and termToString (t: term) =
    case t of
      Atom (Number n) => n
    | Atom (Ident i) => i
    | Atom (Op opr) => "(op " ^ opr ^ ")"
    | Wrapped gs => namedStruct "parens" (map groupToString gs)
    | Block gs => namedStruct "block" (map groupToString gs)
    | Alts blocks => (namedStruct "alts" o map groupToString o List.concat) blocks


  val toString = namedStruct "multi" o map groupToString
end
