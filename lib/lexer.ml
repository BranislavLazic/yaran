open Token

type lexer_error = Lexer_error of string [@@deriving show]

exception Illegal_token_found of string

type lexer = { ch : char option; line : int; column : int } [@@deriving show]

let init_lexer = { ch = None; line = 1; column = 0 }
let is_digit ch = ch >= '0' && ch <= '9'

let is_identifier_start ch =
  (ch >= 'a' && ch <= 'z')
  || (ch >= 'A' && ch <= 'Z')
  || List.mem ch [ '_'; '-'; '?'; '!' ]

let is_identifier ch = is_identifier_start ch || is_digit ch
let is_operator ch = List.mem ch [ '+'; '-'; '*'; '/'; '>'; '<'; '=' ]
let is_whitespace ch = List.mem ch [ ' '; '\t'; '\n'; '\r' ]

let try_next input =
  try Ok (Stream.next input) with Stream.Failure -> Error "End of file"

let read_char input ({ line; column; _ } : lexer) =
  match try_next input with
  | Ok '\n' -> { ch = Some '\n'; line = line + 1; column = 0 }
  | Ok ch -> { ch = Some ch; line; column = column + 1 }
  | Error _ -> { ch = None; line; column }

let check_peek_char cond input =
  match Stream.peek input with Some ch when cond ch -> true | _ -> false

let read_while predicate input initial_lxr initial_char =
  let buffer = Buffer.create 16 in
  Buffer.add_char buffer initial_char;
  let rec read_chars current_lxr =
    if check_peek_char predicate input then
      let next_lxr = read_char input current_lxr in
      match next_lxr.ch with
      | Some c ->
          Buffer.add_char buffer c;
          read_chars next_lxr
      | None -> (Buffer.contents buffer, current_lxr)
    else (Buffer.contents buffer, current_lxr)
  in
  read_chars initial_lxr

(* Rip and tear... until it is None *)
let rec next_token input lexer =
  let lxr = read_char input lexer in
  match lxr.ch with
  | Some ch -> (
      match ch with
      | '"' ->
          let str, final_lxr = read_string input lxr in
          (Str str, final_lxr)
      | '(' -> (OpenParens, lxr)
      | ')' -> (ClosedParens, lxr)
      | c when is_whitespace c -> next_token input lxr
      | '-' when check_peek_char is_digit input -> read_number input lxr '-'
      | c when is_identifier_start c -> handle_identifier input lxr c
      | c when is_digit c || c = '.' -> read_number input lxr c
      | c when is_operator c -> handle_operator input lxr c
      | _ ->
          raise
            (Illegal_token_found
               (Printf.sprintf
                  "Illegal character '%c' found at line %d, column %d" ch
                  lxr.line lxr.column)))
  | None -> (Eof, lxr)

and read_string input lexer =
  let buffer = Buffer.create 32 in
  let rec read_chars current_lxr =
    let next_lxr = read_char input current_lxr in
    match next_lxr.ch with
    | Some '"' -> (Buffer.contents buffer, next_lxr)
    | Some c ->
        Buffer.add_char buffer c;
        read_chars next_lxr
    | None ->
        raise
          (Illegal_token_found
             (Printf.sprintf "Unterminated string at line %d, column %d"
                lexer.line lexer.column))
  in
  read_chars lexer

and handle_identifier input lxr ch =
  let ident_string, final_lxr = read_while is_identifier input lxr ch in
  (Token.lookup_ident ident_string, final_lxr)

and read_number input lxr initial_char =
  let buffer = Buffer.create 16 in
  Buffer.add_char buffer initial_char;
  let has_dot = ref (initial_char = '.') in
  let rec read_rest current_lxr =
    match Stream.peek input with
    | Some c when is_digit c ->
        let next_lxr = read_char input current_lxr in
        Buffer.add_char buffer c;
        read_rest next_lxr
    | Some '.' when not !has_dot ->
        has_dot := true;
        let next_lxr = read_char input current_lxr in
        Buffer.add_char buffer '.';
        read_rest next_lxr
    | _ -> (Buffer.contents buffer, current_lxr)
  in
  let num_string, final_lxr = read_rest lxr in
  try (Num (float_of_string num_string), final_lxr)
  with Failure _ -> (Token.lookup_ident num_string, final_lxr)

and handle_operator input lxr ch =
  let op_string, final_lxr = read_while is_operator input lxr ch in
  (Operator op_string, final_lxr)

let try_read read_fun input lexer =
  try Ok (read_fun input lexer)
  with Illegal_token_found e -> Error (Lexer_error e)

let unsafe_read_all input lexer =
  let rec read_all_acc acc lxr =
    match next_token input lxr with
    | Eof, _ -> List.rev acc
    | tok, new_lxr -> read_all_acc (tok :: acc) new_lxr
  in
  read_all_acc [] lexer

let read_all input lexer = try_read unsafe_read_all input lexer
