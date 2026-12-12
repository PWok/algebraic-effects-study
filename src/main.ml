let _ =
  if Array.length Sys.argv <> 2 then
    (Printf.eprintf "Usage: %s FILE\n" Sys.argv.(0); failwith "")
  else
    try Aelib.pipeline Sys.argv.(1) with
    | Aelib__Utils.Fatal_error -> exit 1