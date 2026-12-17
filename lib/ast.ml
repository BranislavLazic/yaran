type atom =
  | Num of float
  | Ident of string
  | Operator of string
  | Bool of bool
  | Nil
  | Str of string
[@@deriving show]

type sexp = Atom of atom | ListSexp of sexp list [@@deriving show]

let show_sexp_list sexps = String.concat " " (List.map show_sexp sexps)
