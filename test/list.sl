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





let p = {|
do secret = return 100 in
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
    do eq = (LHS == c2) in
    if eq then
      perform print((a, (b, c)); y. return y) 
    else 
      return ()
  )
|} in
pipeline_str p;;
        