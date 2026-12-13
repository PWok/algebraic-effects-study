open Aelib;;
#use "./test/testUtils.ml";;

(* Test 1: reverse print *)
expect_output "Test 1 (reverse print)" ~expected:"2\n1" {|
  let res =
    with (handler
    | Print(s; k) ->
        let _ = k () in
        perform (Print s)
    ) handle (
      let _ = perform (Print 1) in
      perform (Print 2)
    ) 
  in
  return res
|};;

(* Test 2: boolean flip *)
expect_output "Test 2 (boolean flip)" ~expected:"true\nfalse" {|
  with (handler
    | Flip(s; k) -> 
      let _ = k true in
      k false
  ) handle (
    let b = perform Flip in
    perform (Print b)
  )
|};;

(* Test 3: arithmetic precedence *)
expect_output "Test 3 (arithmetic precedence)" ~expected:"18" {|
  let x = 1 + 2 + 3 * (6-1) in
  perform (Print x)
|};;

let expected_triples =
  "(3, (4, 5))\n\
   (4, (3, 5))\n\
   (5, (12, 13))\n\
   (6, (8, 10))\n\
   (8, (6, 10))\n\
   (12, (5, 13))"
;;

(* Test 4a: pythagorean triples *)
expect_output "Test 4a (pythagorean triples)" ~expected:expected_triples {|
  with (handler
    | Num(s; k) ->
        let _ = k 1 in
        let _ = k 2 in
        let _ = k 3 in
        let _ = k 4 in
        let _ = k 5 in
        let _ = k 6 in
        let _ = k 7 in
        let _ = k 8 in
        let _ = k 9 in
        let _ = k 10 in
        let _ = k 11 in
        let _ = k 12 in
        let _ = k 13 in
        k 14
  ) handle (
    let a = perform Num in
    let a2 = a * a in
    let b = perform Num in
    let b2 = b * b in
    let c = perform Num in
    let c2 = c * c in
    let lhs = a2 + b2 in
    let eq = (lhs = c2) in
    if eq then
      perform (Print (a, (b, c))) 
    else 
      return ()
  )
|};;

(* Test 4b: pythagorean triples with sugared binops *)
expect_output "Test 4b (pythagorean triples with sugared binops)" ~expected:expected_triples {|
  with (handler
    | Num(s; k) ->
        let _ = k 1 in
        let _ = k 2 in
        let _ = k 3 in
        let _ = k 4 in
        let _ = k 5 in
        let _ = k 6 in
        let _ = k 7 in
        let _ = k 8 in
        let _ = k 9 in
        let _ = k 10 in
        let _ = k 11 in
        let _ = k 12 in
        let _ = k 13 in
        k 14
  ) handle (
    let a = perform Num in
    let b = perform Num in
    let c = perform Num in
    let eq = (a*a + b*b = c*c) in
    if eq then
      perform (Print (a, (b, c))) 
    else 
      return ()
  )
|};;

(* Test 4c: pythagorean triples with sugared binops and recursion *)
expect_output "Test 4c (pythagorean triples with sugared binops and recursion)" ~expected:expected_triples {|
  (fun max_n ->
    with (handler
      | Num(s; k) ->
        let rec next n =
          let b = (n = max_n) in
          if b then k n 
          else
          let _ = k n in
          let incn = n+1 in
          next incn
        in
        next 1       
    ) handle (
      let a = perform Num in
      let b = perform Num in
      let c = perform Num in
      let eq = (a*a + b*b = c*c) in
      if eq then
        perform (Print (a, (b, c))) 
      else 
        return ()
    )
  ) 14
|};;

(* Test 5: single resume *)
expect_output "Test 5 (single resume)" ~expected:"10" {|
  let res =
    with (handler
    | Foo(u; k) -> k 10
    ) handle (
      perform Foo
    )
  in
  perform (Print res)
|};;

(* Test 6: nested handlers *)
expect_output "Test 6 (nested handlers)" ~expected:"11" {|
  let res =
    with (handler
    | OpA(u; k) -> k 10
    ) handle (
      with (handler
      | OpB(v; k) -> let w = v + 1 in k w
      ) handle (
        let a = perform OpA in
        perform (OpB a)
      )
    )
  in
  perform (Print res)
|};;

(* Test 7: return clause *)
expect_output "Test 7 (return clause)" ~expected:"21" {|
  let res =
    with (handler
    | return x -> let x2 = x * 2 in return x2
    | Foo(u; k) ->
        let r = k 10 in
        let r1 = r + 1 in
        return r1
    ) handle (
      perform Foo
    )
  in
  perform (Print res)
|};;

(* Test 8: handler scoping *)
expect_output "Test 8 (handler scoping)" ~expected:"99" {|
  let res =
    with (handler
    | Foo(u; k) ->
        with (handler
        | Baz(v; k2) -> return 99
        ) handle (
          k ()
        )
    ) handle (
      let _ = perform Foo in
      perform Baz
    )
  in
  perform (Print res)
|};;

(* Test 9: global definitions *)
expect_output "Test 9 (global definitions)" ~expected:"1\n2\n3" {|
  ;;
  let a = return 1 in return a
  let id = return (fun x -> return x)
  let x =
    let b = return 1 in
    return b
  ;;
  id
  true;;
  perform (Print x)
  let y = 1+1
  let z = return 3;;
  perform (Print y);;
  perform (Print z);;
  1+2
  let _ = return 7
|};;

(* Test 10: simple recursion -- factorial *)
expect_output "Test 10: (simple recursion)" ~expected:"120" {|
  let rec factorial n =
    let b = (n = 0 ) in 
    if b then return 1
    else 
    let de_n = n-1 in
    let fc = factorial de_n in
    let n = n * fc in
    return n
  in
  let fc = factorial 5 in
  perform (Print fc)
|};;



(* Test 11: branching recursion -- fibonacci *)
expect_output "Test 11 (branching recursion)" ~expected:"13" {|
  let rec fib n =
    let b0 = (n = 0) in
    if b0 then return 0
    else
      let b1 = (n = 1) in
      if b1 then return 1
      else
        let n1 = n - 1 in
        let f1 = fib n1 in
        let n2 = n - 2 in
        let f2 = fib n2 in
        let res = f1 + f2 in
        return res
  in
  let res = fib 7 in
  perform (Print res)
|};;

(* Test 12: recursion with effect handler *)
expect_output "Test 12 (recursion with effect handler)" ~expected:"10" {|
  let res =
    with (handler
    | Add(x; k) ->
        let rest = k () in
        let total = x + rest in
        return total
    ) handle (
      let rec sum_to n =
        let b = (n = 0) in
        if b then return 0
        else
          let _ = perform (Add n) in
          let prev = n - 1 in
          sum_to prev
      in
      sum_to 4
    )
  in
  perform (Print res)
|};;

expect_output "Test 13a (handle return)" ~expected:"15" {|
  let res =
    with (handler
    | return x -> return (x, 0)
    | Add(y; k) ->
      let res = k () in
      let x = fst res in
      let acc = snd res in
      let sum = y + acc in
      return (x, sum)
    ) handle (
      let _ = perform (Add 1) in
      let _ = perform (Add 2) in
      let _ = perform (Add 3) in
      let _ = perform (Add 4) in
      perform (Add 5)
    )
  in
  let n = snd res in
  perform (Print n)
|};;

expect_output "Test 13b (handle return with strings)" ~expected:"\"12345\"" {|
  let res =
    with (handler
    | return x -> return (x, "")
    | Print(s; k) ->
      let res = k () in
      let x = fst res in
      let acc = snd res in
      let sum = s ^ acc in
      return (x, sum)
    ) handle (
      let _ = perform (Print "1") in
      let _ = perform (Print "2") in
      let _ = perform (Print "3") in
      let _ = perform (Print "4") in
      perform (Print "5")
    )
  in
  let n = snd res in
  perform (Print n)
|};;

expect_output "Test 14a (sugared let)" ~expected:"2" {|
  let f x y =
    x-y
  in
  let t = f 5 in
  let n = t 3 in
  perform (Print n)
|};;

expect_output "Test 14b (sugared toplevel let)" ~expected:"2" {|
  let f x y =
    x-y
  let t = f 5 
  let n = t 3;;
  perform (Print n)
|};;

expect_output "Test 14c (sugared let rec)" ~expected:"5" {|
  let rec f x y =
    let t = (x = 0) in
    if t then return y 
    else
    let y = y+1 in
    let t = f 0 in
    t y
    in
  let t = f 5 in
  let n = t 4 in
  perform (Print n)
|};;

expect_output "Test 14d (sugared toplevel let rec)" ~expected:"5" {|
  let rec f x y =
    let t = (x = 0) in
    if t then return y 
    else
    let y = y+1 in
    let t = f 0 in
    t y

  let t = f 5 
  let n = t 4 ;;
  perform (Print n)
|};;

(* TODO: more tests for sugred `let`s and `let rec`s *)

let () =
  Printf.printf "\nResults: %s, %s\n"
    (green (Printf.sprintf "%d passed" !passed))
    (if !failed = 0 then dim "0 failed" else red (Printf.sprintf "%d failed" !failed))
;;
