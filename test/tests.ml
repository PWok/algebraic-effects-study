open AlgebraicEffects;;

(* should first print 2 then 1 *)
print_endline "Test 1 (reverse print): expected behaviour: should first print 2 then 1";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;


(* should first print true then false *)
print_endline "Test 2 (boolean flip): expected behaviour: should first print true then false";;
let p = {|
with (handler
  | Flip(s; k) -> 
    let _ = k true in
    k false
) handle (
  let b = perform Flip in
  perform (Print b)
)
|} in
pipeline_str p;;
print_endline "";;


(* should print 18 *)
print_endline "Test 3 (arithmetic precedence): expected behaviour: should print 18";;
{|
let x = 1 + 2 + 3 * (6-1) in
perform (Print x)
|} |> pipeline_str;;
print_endline "";;


(* should list pythogorean triples up to 14 *)
print_endline "Test 4a (pythagorean triples): expected behaviour: should list pythogorean triples up to 14";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;

(* should list pythogorean triples up to 14 *)
print_endline "Test 4b (pythagorean triples): expected behaviour: should list pythogorean triples up to 14";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;


(* should print 10 once *)
print_endline "Test 5 (single resume): expected behaviour: should print 10 once";;
let p = {|
  let res =
    with (handler
    | Foo(u; k) -> k 10
    ) handle (
      perform Foo
    )
  in
  perform (Print res)
|} in
pipeline_str p;;
print_endline "";;


(* should print 11 once *)
print_endline "Test 6 (nested handlers): expected behaviour: should print 11 once";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;


(* should print 21 once *)
print_endline "Test 7 (return clause): expected behaviour: should print 21 once";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;


(* should print 99 once *)
print_endline "Test 8 (handler scoping): expected behaviour: should print 99 once";;
let p = {|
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
|} in
pipeline_str p;;
print_endline "";;