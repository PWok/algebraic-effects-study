(* should first print 2 then 1 *)
print_endline "Test 1 (reverse print): expected behaviour: should first print 2 then 1";;
let p = {|
  do res =
    with (handler
    | print(s; k) ->
        do _ = k () in
        perform print(s; y . return y)
    ) handle (
      do _ = perform print(1; y . return y) in
      perform print(2; y.return y)
    ) 
  in
  return res
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should first print true then false *)
print_endline "Test 2 (boolean flip): expected behaviour: should first print true then false";;
let p = {|
with (handler
  | flip(s; k) -> 
    do _ = k true in
    k false
) handle (
  do b = perform flip((); y. return y) in
  perform print(b; y. return y)
)
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should print 18 *)
print_endline "Test 3 (arithmetic precedence): expected behaviour: should print 18";;
{|
do x = 1 + 2 + 3 * (6-1) in
perform print(x; y. return y)
|} |> pipeline_str;;
print_endline "\n----------------------------------------\n";;


(* should list pythogorean triples up to 14 *)
print_endline "Test 4 (pythagorean triples): expected behaviour: should list pythogorean triples up to 14";;
let p = {|
  with (handler
    | num(s; k) ->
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
    do a = perform num((); y. return y) in
    do a2 = a * a in
    do b = perform num((); y. return y) in
    do b2 = b * b in
    do c = perform num((); y. return y) in
    do c2 = c * c in
    do LHS = a2 + b2 in
    do eq = (LHS = c2) in
    if eq then
      perform print((a, (b, c)); y. return y) 
    else 
      return ()
  )
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should print 10 once *)
print_endline "Test 5 (single resume): expected behaviour: should print 10 once";;
let p = {|
  do res =
    with (handler
    | foo(u; k) -> k 10
    ) handle (
      perform foo((); y. return y)
    )
  in
  perform print(res; y. return y)
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should print 11 once *)
print_endline "Test 6 (nested handlers): expected behaviour: should print 11 once";;
let p = {|
  do res =
    with (handler
    | opA(u; k) -> k 10
    ) handle (
      with (handler
      | opB(v; k) -> do w = v + 1 in k w
      ) handle (
        do a = perform opA((); y. return y) in
        perform opB(a; y. return y)
      )
    )
  in
  perform print(res; y. return y)
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should print 21 once *)
print_endline "Test 7 (return clause): expected behaviour: should print 21 once";;
let p = {|
  do res =
    with (handler
    | return x -> do x2 = x * 2 in return x2
    | foo(u; k) ->
        do r = k 10 in
        do r1 = r + 1 in
        return r1
    ) handle (
      perform foo((); y. return y)
    )
  in
  perform print(res; y. return y)
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;


(* should print 99 once *)
print_endline "Test 8 (handler scoping): expected behaviour: should print 99 once";;
let p = {|
  do res =
    with (handler
    | foo(u; k) ->
        with (handler
        | baz(v; k2) -> return 99
        ) handle (
          k ()
        )
    ) handle (
      do _ = perform foo((); y. return y) in
      perform baz((); y. return y)
    )
  in
  perform print(res; y. return y)
|} in
pipeline_str p;;
print_endline "\n----------------------------------------\n";;