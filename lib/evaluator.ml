open Ast

type any_val =
  | NumVal of float
  | BoolVal of bool
  | StrVal of string
  | NilVal
  | Closure of { params : Ast.sexp list; body : Ast.sexp; env : local_env }
  | Builtin of (any_val list -> any_val)

and local_env = {
  values : (string, any_val) Hashtbl.t;
  parent : local_env option;
}

exception Unsupported_operation of string
exception Not_a_list of string

let init_local_env env = { values = Hashtbl.create 128; parent = Some env }

let show_yaran_val = function
  | NumVal n -> string_of_float n
  | BoolVal b -> string_of_bool b
  | StrVal s -> s
  | NilVal -> "nil"
  | Closure _ -> "<closure>"
  | Builtin _ -> "<builtin>"

let to_num = function
  | NumVal n -> n
  | _ -> raise (Unsupported_operation "Not a number")

let fold_op f init args = NumVal (List.fold_left f init (List.map to_num args))

let fold_op1 name f args =
  match List.map to_num args with
  | [] ->
      raise
        (Unsupported_operation
           (Printf.sprintf "%s requires at least one number." name))
  | h :: t -> NumVal (List.fold_left f h t)

let binary_num_op name f args =
  match List.map to_num args with
  | [ a; b ] -> f a b
  | _ ->
      raise
        (Unsupported_operation
           (Printf.sprintf "%s requires exactly two numbers." name))

let cmp op = binary_num_op "Comparison" (fun a b -> BoolVal (op a b))

let builtin_ops =
  [
    ("+", fold_op ( +. ) 0.0);
    ("-", fold_op1 "Subtraction" ( -. ));
    ("*", fold_op ( *. ) 1.0);
    ("/", fold_op1 "Division" ( /. ));
    ("mod", binary_num_op "mod" (fun a b -> NumVal (Float.rem a b)));
    (">", cmp ( > ));
    ("<", cmp ( < ));
    (">=", cmp ( >= ));
    ("<=", cmp ( <= ));
    ("=", cmp ( = ));
    ( "string-length",
      fun args ->
        match args with
        | [ StrVal s ] -> NumVal (float_of_int (String.length s))
        | _ -> raise (Unsupported_operation "string-length expects a string") );
    ( "string-append",
      fun args ->
        let strings =
          List.map
            (function
              | StrVal s -> s
              | _ ->
                  raise (Unsupported_operation "string-append expects strings"))
            args
        in
        StrVal (String.concat "" strings) );
    ( "substring",
      fun args ->
        match args with
        | [ StrVal s; NumVal start; NumVal len ] -> (
            try StrVal (String.sub s (int_of_float start) (int_of_float len))
            with Invalid_argument _ ->
              raise (Unsupported_operation "substring index out of bounds"))
        | _ ->
            raise
              (Unsupported_operation
                 "substring expects a string and two numbers") );
    ( "string-upcase",
      fun args ->
        match args with
        | [ StrVal s ] -> StrVal (String.uppercase_ascii s)
        | _ -> raise (Unsupported_operation "string-upcase expects a string") );
    ( "string-downcase",
      fun args ->
        match args with
        | [ StrVal s ] -> StrVal (String.lowercase_ascii s)
        | _ -> raise (Unsupported_operation "string-downcase expects a string")
    );
  ]

let rec eval sexp env =
  match sexp with
  | Atom (Num n) -> NumVal n
  | Atom (Bool b) -> BoolVal b
  | Atom (Str s) -> StrVal s
  | Atom Nil -> NilVal
  | Atom (Ident id) | Atom (Operator id) -> eval_identifier id env
  | ListSexp [] -> NilVal
  | ListSexp (Atom (Ident "define") :: tail) -> eval_define tail env
  | ListSexp (Atom (Ident "if") :: tail) -> eval_if tail env
  | ListSexp (head :: tail) ->
      let func = eval head env in
      let args = List.map (fun arg -> eval arg env) tail in
      apply_func func args

and eval_define args env =
  match args with
  | [ Atom (Ident name); value ] ->
      Hashtbl.replace env.values name (eval value env);
      NilVal
  | [ ListSexp (Atom (Ident name) :: params); body ] ->
      Hashtbl.replace env.values name (Closure { params; body; env });
      NilVal
  | _ -> raise (Unsupported_operation "Invalid define syntax")

and eval_if args env =
  match args with
  | [ cond; then_branch ] -> eval_if [ cond; then_branch; Atom Nil ] env
  | [ cond; then_branch; else_branch ] -> (
      match eval cond env with
      | BoolVal true -> eval then_branch env
      | BoolVal false -> eval else_branch env
      | _ -> raise (Unsupported_operation "Condition must be a boolean"))
  | _ -> raise (Unsupported_operation "Invalid if syntax")

and eval_identifier id env =
  try Hashtbl.find env.values id
  with Not_found -> (
    match env.parent with
    | Some p -> eval_identifier id p
    | None ->
        raise
          (Unsupported_operation (Printf.sprintf "Unknown identifier: %s" id)))

and apply_func func args =
  match func with
  | Builtin f -> f args
  | Closure { params; body; env } ->
      let expected = List.length params and given = List.length args in
      if expected <> given then
        raise
          (Unsupported_operation
             (Printf.sprintf "Expected %d argument(s), got %d" expected given));
      let local_env = init_local_env env in
      List.iter2
        (fun param arg ->
          match param with
          | Atom (Ident name) -> Hashtbl.replace local_env.values name arg
          | _ -> raise (Unsupported_operation "Invalid parameter list"))
        params args;
      eval body local_env
  | _ ->
      raise
        (Unsupported_operation
           (Printf.sprintf "Not a function: %s" (show_yaran_val func)))
