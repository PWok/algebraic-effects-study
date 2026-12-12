open AlgebraicEffects



let green s = "\027[1;32m" ^ s ^ "\027[0m"
let red s   = "\027[1;31m" ^ s ^ "\027[0m"
let dim s   = "\027[2m" ^ s ^ "\027[0m"

let passed = ref 0
let failed = ref 0

let capture_stderr f =
  flush stdout;
  flush stderr;
  Format.pp_print_flush Format.err_formatter ();
  let tmp_file, tmp_oc = Filename.open_temp_file "ae_neg_test_" ".err" in
  let orig_stderr = Unix.dup Unix.stderr in
  let restore () =
    flush stderr;
    Format.pp_print_flush Format.err_formatter ();
    Unix.dup2 orig_stderr Unix.stderr;
    Unix.close orig_stderr;
    close_out_noerr tmp_oc
  in
  let res =
    try
      Unix.dup2 (Unix.descr_of_out_channel tmp_oc) Unix.stderr;
      let r = f () in
      restore ();
      Ok r
    with exn ->
      restore ();
      Error exn
  in
  let ic = open_in tmp_file in
  let err_out = really_input_string ic (in_channel_length ic) in
  close_in_noerr ic;
  (try Sys.remove tmp_file with _ -> ());
  (err_out, res)

let normalize s =
  s
  |> String.split_on_char '\n'
  |> List.map String.trim
  |> List.filter (fun line -> line <> "")
  |> String.concat "\n"

let print_captured raw_err =
  let cleaned = normalize raw_err in
  if cleaned <> "" then
    cleaned
    |> String.split_on_char '\n'
    |> List.iter (fun line -> Printf.printf "%s\n%!" (dim ("  │ " ^ line)))

let contains_substring ~sub s =
  let sub_len = String.length sub in
  let s_len = String.length s in
  if sub_len = 0 then true
  else if sub_len > s_len then false
  else
    let rec check i =
      if i > s_len - sub_len then false
      else if String.sub s i sub_len = sub then true
      else check (i + 1)
    in
    check 0

(* Optional ?expect_msg verifies that stderr contains a specific substring
   (e.g., ~expect_msg:"unexpected token" for parse tests). *)
let expect_fatal_error ?expect_msg name code =
  Printf.printf "Negative Test (%s): %!" name;
  let raw_err, res = capture_stderr (fun () -> pipeline_str code |> ignore) in
  match res with
  | Ok () ->
      incr failed;
      Printf.printf "%s (expected Fatal_error, but execution succeeded!)\n%!"
        (red "FAILED");
      print_captured raw_err
  | Error AlgebraicEffects__Utils.Fatal_error ->
      begin match expect_msg with
      | Some expected when not (contains_substring ~sub:expected raw_err) ->
          incr failed;
          Printf.printf "%s (Fatal_error raised, but expected message containing %S)\n%!"
            (red "FAILED")
            expected;
          print_captured raw_err
      | _ ->
          incr passed;
          Printf.printf "%s %s\n%!" (green "PASSED") (dim "(caught Fatal_error)");
          print_captured raw_err
      end
  | Error exn ->
      incr failed;
      Printf.printf "%s (unexpected exception: %s)\n%!"
        (red "FAILED")
        (Printexc.to_string exn);
      print_captured raw_err
;;


let capture_stdout f =
  flush stdout;
  let tmp_file, tmp_oc = Filename.open_temp_file "ae_test_" ".out" in
  let orig_stdout = Unix.dup Unix.stdout in
  let restore () =
    flush stdout;
    Unix.dup2 orig_stdout Unix.stdout;
    Unix.close orig_stdout;
    close_out_noerr tmp_oc
  in
  let res =
    try
      Unix.dup2 (Unix.descr_of_out_channel tmp_oc) Unix.stdout;
      let r = f () in
      restore ();
      Ok r
    with exn ->
      restore ();
      Error exn
  in
  let ic = open_in tmp_file in
  let out = really_input_string ic (in_channel_length ic) in
  close_in_noerr ic;
  (try Sys.remove tmp_file with _ -> ());
  (out, res)


let indent prefix s =
  s
  |> String.split_on_char '\n'
  |> List.map (fun line -> prefix ^ line)
  |> String.concat "\n"


let expect_output name ~expected code =
  Printf.printf "Positive Test (%s): %!" name;
  let raw_out, res = capture_stdout (fun () -> pipeline_str code |> ignore) in
  match res with
  | Error exn ->
      incr failed;
      Printf.printf "%s (unexpected exception: %s)\n%!"
        (red "FAILED")
        (Printexc.to_string exn);
      print_captured raw_out
  | Ok () ->
      let actual = normalize raw_out in
      let expected = normalize expected in
      if actual = expected then begin
        incr passed;
        Printf.printf "%s\n%!" (green "PASSED");
        print_captured raw_out
      end else begin
        incr failed;
        Printf.printf "%s\n  expected:\n%s\n  actual:\n%s\n%!"
          (red "FAILED")
          (indent "    " expected)
          (indent "    " actual)
      end
;;