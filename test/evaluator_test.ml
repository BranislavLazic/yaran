open Yaran
open Ast
open Evaluator
open Alcotest

let test_env () =
  let env = { values = Hashtbl.create 10; parent = None } in
  List.iter
    (fun (name, func) -> Hashtbl.add env.values name (Builtin func))
    builtin_ops;
  env

let yaran_val_testable =
  testable (fun ppf v -> Fmt.string ppf (show_yaran_val v)) ( = )

let test_eval_num () =
  let env = test_env () in
  let result = eval (Atom (Num 123.0)) env in
  Alcotest.(check yaran_val_testable) "evaluates number" (NumVal 123.0) result

let test_eval_bool () =
  let env = test_env () in
  let result = eval (Atom (Bool true)) env in
  Alcotest.(check yaran_val_testable) "evaluates boolean" (BoolVal true) result

let test_eval_add () =
  let env = test_env () in
  let sexp = ListSexp [ Atom (Ident "+"); Atom (Num 1.0); Atom (Num 2.0) ] in
  let result = eval sexp env in
  Alcotest.(check yaran_val_testable) "evaluates addition" (NumVal 3.0) result

let test_eval_define () =
  let env = test_env () in
  let sexp =
    ListSexp [ Atom (Ident "define"); Atom (Ident "x"); Atom (Num 10.0) ]
  in
  let result = eval sexp env in
  Alcotest.(check yaran_val_testable) "evaluates define" NilVal result;
  let value = Hashtbl.find env.values "x" in
  Alcotest.(check yaran_val_testable) "defines variable" (NumVal 10.0) value

let test_eval_define_fun () =
  let env = test_env () in
  let sexp =
    ListSexp
      [
        Atom (Ident "define");
        ListSexp [ Atom (Ident "add"); Atom (Ident "x"); Atom (Ident "y") ];
        ListSexp [ Atom (Ident "+"); Atom (Ident "x"); Atom (Ident "y") ];
      ]
  in
  let result = eval sexp env in
  Alcotest.(check yaran_val_testable) "evaluates define function" NilVal result;
  let value = Hashtbl.find env.values "add" in
  match value with Closure _ -> () | _ -> fail "Expected a closure"

let test_eval_fun_application () =
  let env = test_env () in
  let define_sexp =
    ListSexp
      [
        Atom (Ident "define");
        ListSexp [ Atom (Ident "add"); Atom (Ident "x"); Atom (Ident "y") ];
        ListSexp [ Atom (Ident "+"); Atom (Ident "x"); Atom (Ident "y") ];
      ]
  in
  let _ = eval define_sexp env in
  let apply_sexp =
    ListSexp [ Atom (Ident "add"); Atom (Num 1.0); Atom (Num 2.0) ]
  in
  let result = eval apply_sexp env in
  Alcotest.(check yaran_val_testable) "applies function" (NumVal 3.0) result

let test_eval_if_then () =
  let env = test_env () in
  let sexp =
    ListSexp
      [ Atom (Ident "if"); Atom (Bool true); Atom (Num 1.0); Atom (Num 2.0) ]
  in
  let result = eval sexp env in
  Alcotest.(check yaran_val_testable) "evaluates if-then" (NumVal 1.0) result

let test_eval_if_else () =
  let env = test_env () in
  let sexp =
    ListSexp
      [ Atom (Ident "if"); Atom (Bool false); Atom (Num 1.0); Atom (Num 2.0) ]
  in
  let result = eval sexp env in
  Alcotest.(check yaran_val_testable) "evaluates if-else" (NumVal 2.0) result

let eval_program code =
  let env = test_env () in
  let sexps = Result.get_ok (Parser.parse (Stream.of_string code)) in
  List.fold_left (fun _ sexp -> eval sexp env) NilVal sexps

let check_eval msg expected code =
  check yaran_val_testable msg expected (eval_program code)

let check_eval_error msg code =
  match eval_program code with
  | exception Unsupported_operation _ -> ()
  | v -> fail (msg ^ ": expected an error, got " ^ show_yaran_val v)

let test_eval_mod () = check_eval "mod" (NumVal 1.0) "(mod 7 3)"

let test_eval_negative_literal () =
  check_eval "negative literal" (NumVal (-1.0)) "(+ -3 2)"

let test_eval_operator_as_value () =
  check_eval "operator passed as value" (NumVal 5.0)
    "(define (app f a b) (f a b)) (app + 2 3)"

let test_eval_call_returned_function () =
  check_eval "calls the returned function" (NumVal 42.0)
    "(define (z) 42) (define (k) z) ((k))"

let test_eval_arity_mismatch () =
  check_eval_error "too many args" "(define (f x) x) (f 1 2)";
  check_eval_error "too few args" "(define (f x y) x) (f 1)"

let test_eval_substring_out_of_bounds () =
  check_eval_error "substring bounds" "(substring \"hi\" 1 5)"

let test_eval_ident_with_digits () =
  check_eval "identifier with digits" (NumVal 3.0) "(define x1 3) x1"

let test_eval_ident_punctuation () =
  check_eval "? and ! in identifiers" (BoolVal true)
    "(define (zero? x) (= x 0)) (zero? 0)"

let test_eval_nil () = check_eval "nil" NilVal "nil"

let test_eval_crlf () = check_eval "CRLF input" (NumVal 3.0) "(+ 1\r\n 2)\r\n"

let test_eval_redefine () =
  check_eval "redefine" (NumVal 2.0) "(define x 1) (define x 2) x"

let () =
  run "Evaluator"
    [
      ( "basic types",
        [
          test_case "number" `Quick test_eval_num;
          test_case "boolean" `Quick test_eval_bool;
        ] );
      ( "arithmetic operations",
        [
          test_case "addition" `Quick test_eval_add;
          test_case "mod" `Quick test_eval_mod;
          test_case "negative literal" `Quick test_eval_negative_literal;
        ] );
      ( "regressions",
        [
          test_case "operator as value" `Quick test_eval_operator_as_value;
          test_case "call returned function" `Quick
            test_eval_call_returned_function;
          test_case "arity mismatch" `Quick test_eval_arity_mismatch;
          test_case "substring out of bounds" `Quick
            test_eval_substring_out_of_bounds;
          test_case "identifier with digits" `Quick test_eval_ident_with_digits;
          test_case "identifier punctuation" `Quick test_eval_ident_punctuation;
          test_case "nil" `Quick test_eval_nil;
          test_case "CRLF input" `Quick test_eval_crlf;
          test_case "redefine" `Quick test_eval_redefine;
        ] );
      ( "special forms",
        [
          test_case "define variable" `Quick test_eval_define;
          test_case "define function" `Quick test_eval_define_fun;
          test_case "if-then" `Quick test_eval_if_then;
          test_case "if-else" `Quick test_eval_if_else;
        ] );
      ( "function application",
        [ test_case "apply function" `Quick test_eval_fun_application ] );
    ]
