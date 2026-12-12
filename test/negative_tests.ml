open AlgebraicEffects
#use "./test/testUtils.ml";;
(* =========================================================================
   1. PARSER / GRAMMAR NEGATIVE TESTS
   ========================================================================= *)

(* RETURN requires a `value`, not a `comp` (binop or perform) *)
expect_fatal_error "parse: computation inside return" {|
  return (1 + 2)
|};;

(* IF condition must be a `value`, not a `comp` *)
expect_fatal_error "parse: comparison directly in if condition" {|
  if (1 = 1) then return 1 else return 0
|};;

(* WITH requires a `value`, and `handler` is only a value when parenthesized *)
expect_fatal_error "parse: unparenthesized handler in with-handle" {|
  with handler
    | Foo(u; k) -> k ()
  handle
    perform Foo
|};;

(* Application requires both sides to be `value_simple_data`, disallowing curried calls *)
expect_fatal_error "parse: curried application without intermediate let" {|
  let f = return (fun x -> return (fun y -> x + y)) in
  f 1 2
|};;

(* PERFORM with argument requires a `value` and parentheses around `(Op v)` *)
expect_fatal_error "parse: computation argument to perform" {|
  perform (Print (1 + 2))
|};;

expect_fatal_error "parse: perform argument without parentheses" {|
  perform Print 1
|};;

(* Handler `return` clause must come before operation clauses *)
expect_fatal_error "parse: return clause after operation clause" {|
  with (handler
    | Foo(u; k) -> k 1
    | return x -> return x
  ) handle (
    perform Foo
  )
|};;

(* Empty handler has neither a return clause nor any operation clauses *)
expect_fatal_error "parse: empty handler" {|
  with (handler) handle (return 1)
|};;

(* Operation clauses require `(arg; k)` and an uppercase CIDENT *)
expect_fatal_error "parse: operation clause missing continuation parameter" {|
  with (handler
    | Foo(u) -> return u
  ) handle (
    perform (Foo 1)
  )
|};;

expect_fatal_error "parse: lowercase operation identifier" {|
  with (handler
    | foo(u; k) -> k ()
  ) handle (
    perform Foo
  )
|};;

(* EQ and NEQ are %nonassoc, so chained comparisons are disallowed *)
expect_fatal_error "parse: chained equality" {|
  1 = 1 = true
|};;

(* FUN and LET only bind IDENT, not unit `()` or tuple patterns *)
expect_fatal_error "parse: unit pattern in fun" {|
  let f = return (fun () -> return 1) in
  f ()
|};;

expect_fatal_error "parse: tuple destructuring in let" {|
  let (a, b) = return (1, 2) in
  return a
|};;

(* Global `let` must be followed by `;;`, `let`, or EOF — not a bare computation *)
expect_fatal_error "parse: missing ;; between global let and expression" {|
  let x = return 1
  perform (Print x)
|};;

(* =========================================================================
   2. RUNTIME / SCOPING / EFFECT NEGATIVE TESTS
   ========================================================================= *)

expect_fatal_error "runtime: unbound variable" {|
  return does_not_exist
|};;

expect_fatal_error "runtime: local let-in binding escaping scope" {|
  let _ = (let secret = return 42 in return secret) in
  return secret
|};;

expect_fatal_error "runtime: unhandled operation" {|
  perform UnhandledOp
|};;

(* In deep handlers, an operation clause runs outside the handler itself,
   so re-performing Foo without an outer Foo handler must fail *)
expect_fatal_error "runtime: performing effect inside its own handler without outer handler" {|
  with (handler
    | Foo(u; k) -> perform Foo
  ) handle (
    perform Foo
  )
|};;

(* Closure capturing an effect operation invoked outside the dynamic extent of its handler *)
expect_fatal_error "runtime: effect invoked after handler has exited" {|
  let escaped =
    with (handler
      | Foo(u; k) -> k 42
    ) handle (
      return (fun u -> perform Foo)
    )
  in
  escaped ()
|};;

expect_fatal_error "runtime: arithmetic on boolean" {|
  1 + true
|};;

expect_fatal_error "runtime: non-boolean in if condition" {|
  if 1 then return 10 else return 20
|};;

expect_fatal_error "runtime: applying a non-function value" {|
  let not_a_fn = return 42 in
  not_a_fn 10
|};;

expect_fatal_error "runtime: handling with a non-handler value" {|
  let not_a_handler = return 99 in
  with not_a_handler handle (return 1)
|};;

let () =
  Printf.printf "\nResults: %s, %s\n"
    (green (Printf.sprintf "%d passed" !passed))
    (if !failed = 0 then dim "0 failed" else red (Printf.sprintf "%d failed" !failed))
;;