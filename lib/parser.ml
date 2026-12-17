open Ast
open Token

type parser_error = Parser_error of string [@@deriving show]

exception Unmatched_parens of string

let rec parse_one tokens =
  match tokens with
  | [] | Eof :: _ -> raise (Unmatched_parens "Unexpected end of input")
  | OpenParens :: rest ->
      let sexps, remaining_tokens = parse_list rest in
      (ListSexp sexps, remaining_tokens)
  | ClosedParens :: _ -> raise (Unmatched_parens "Unmatched )")
  | Bool b :: rest -> (Atom (Bool b), rest)
  | Nil :: rest -> (Atom Nil, rest)
  | Ident id :: rest -> (Atom (Ident id), rest)
  | Num n :: rest -> (Atom (Num n), rest)
  | Operator op :: rest -> (Atom (Operator op), rest)
  | Str s :: rest -> (Atom (Str s), rest)

and parse_list tokens =
  match tokens with
  | [] -> raise (Unmatched_parens "Unmatched (")
  | ClosedParens :: rest -> ([], rest)
  | _ ->
      let sexp, rest = parse_one tokens in
      let sexps, remaining_tokens = parse_list rest in
      (sexp :: sexps, remaining_tokens)

let rec parse_all = function
  | [] -> []
  | tokens ->
      let sexp, rest = parse_one tokens in
      sexp :: parse_all rest

let parse input =
  match Lexer.read_all input Lexer.init_lexer with
  | Ok toks -> (
      try Ok (parse_all toks)
      with Unmatched_parens err -> Error (Parser_error err))
  | Error (Lexer_error err) -> Error (Parser_error err)
