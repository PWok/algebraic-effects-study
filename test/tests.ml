open AlgebraicEffects;;

(* should first print 2 then 1 *)
print_endline "Test 1 (reverse print): expected behaviour: should first print 2 then 1";;
let p = {|
  do res =
    with (handler
    | Print(s; k) ->
        do _ = k () in
        perform (Print s)
    ) handle (
      do _ = perform (Print 1) in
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
    do _ = k true in
    k false
) handle (
  do b = perform Flip in
  perform (Print b)
)
|} in
pipeline_str p;;
print_endline "";;


(* should print 18 *)
print_endline "Test 3 (arithmetic precedence): expected behaviour: should print 18";;
{|
do x = 1 + 2 + 3 * (6-1) in
perform (Print x)
|} |> pipeline_str;;
print_endline "";;


(* should list pythogorean triples up to 14 *)
print_endline "Test 4a (pythagorean triples): expected behaviour: should list pythogorean triples up to 14";;
let p = {|
  with (handler
    | Num(s; k) ->
        do _ = k 1 in
        do _ = k 2 in
        do _ = k 3 in
        do _ = k 4 in
        do _ = k 5 in
        do _ = k 6 in
        do _ = k 7 in
        do _ = k 8 in
        do _ = k 9 in
        do _ = k 10 in
        do _ = k 11 in
        do _ = k 12 in
        do _ = k 13 in
        k 14
  ) handle (
    do a = perform Num in
    do a2 = a * a in
    do b = perform Num in
    do b2 = b * b in
    do c = perform Num in
    do c2 = c * c in
    do lhs = a2 + b2 in
    do eq = (lhs = c2) in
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
        do _ = k 1 in
        do _ = k 2 in
        do _ = k 3 in
        do _ = k 4 in
        do _ = k 5 in
        do _ = k 6 in
        do _ = k 7 in
        do _ = k 8 in
        do _ = k 9 in
        do _ = k 10 in
        do _ = k 11 in
        do _ = k 12 in
        do _ = k 13 in
        k 14
  ) handle (
    do a = perform Num in
    do b = perform Num in
    do c = perform Num in
    do eq = (a*a + b*b = c*c) in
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
  do res =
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
  do res =
    with (handler
    | OpA(u; k) -> k 10
    ) handle (
      with (handler
      | OpB(v; k) -> do w = v + 1 in k w
      ) handle (
        do a = perform OpA in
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
  do res =
    with (handler
    | return x -> do x2 = x * 2 in return x2
    | Foo(u; k) ->
        do r = k 10 in
        do r1 = r + 1 in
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
  do res =
    with (handler
    | Foo(u; k) ->
        with (handler
        | Baz(v; k2) -> return 99
        ) handle (
          k ()
        )
    ) handle (
      do _ = perform Foo in
      perform Baz
    )
  in
  perform (Print res)
|} in
pipeline_str p;;
print_endline "";;