open Ast
open RuntimeValues




(* TODO: evaluator should throw different Exception types then parser... *)

let transform_handler (h: handler) (env: env) : rvalue = 
  let inner (cls: handler_clause list) : handler_env =
    let cls = List.map (
      fun (op, x, cont, c) -> 
        let Op op_name = op.data in (op_name, (x, cont, c))
      ) cls
    in
    cls |> List.to_seq |> StrMap.of_seq
  in
  match h.data with
  | HRetHandler ((x, c), cls) -> RHandler(Some (x, c), inner cls, env)
  | HHandler cls              -> RHandler(None, inner cls, env)


let rec eval_value (v: value) (env: env) = 
  match v.data with
  | VVar x -> begin
    match StrMap.find_opt x env with
      | Some v -> v
      | None -> Utils.report_error v "Variable %s not found in enviroment" x
    end
  | VUnit -> RUnit
  | VBool b -> RBool b
  | VNum x -> RNum x
  | VStr s -> RString s
  | VPair(v1, v2) -> RPair (eval_value v1 env, eval_value v2 env)
  | VLam(x, c) -> RClosure(x, c, env)
  | VHandler h -> transform_handler h env  

let find_matching_clause (handler_env: handler_env) (op: op) = 
  let Op(op_name) = op.data in
  StrMap.find_opt op_name handler_env




let rec eval_cps (c: comp) (env: env) (ret_cont: ret_cont) (eff_cont: eff_cont) =
  match c.data with 
  | CRet v -> 
    let rv = eval_value v env in
    ret_cont rv
  | CIf(v, c1, c2) -> 
    begin match eval_value v env with 
    | RBool true  -> eval_cps c1 env ret_cont eff_cont
    | RBool false -> eval_cps c2 env ret_cont eff_cont
    | _  as rv    -> Utils.report_error c "Non-bool value (%s) in if condition" (string_of_rvalue rv)
    end
  | CApp(v1, v2) -> 
    let rv1 = eval_value v1 env in
    let rv2 = eval_value v2 env in
    begin match rv1 with
      | RClosure (x, body, clos_env) ->
        eval_cps body (StrMap.add x rv2 clos_env) ret_cont eff_cont
      | RRecClosure (f, x, body, clos_env) ->
        let body_env = clos_env |> StrMap.add f rv1 |> StrMap.add x rv2 in
        eval_cps body body_env ret_cont eff_cont
      | RCont k_fn ->
        k_fn rv2 ret_cont eff_cont
      | RMetaFunc mf ->
        ret_cont (mf rv2)
      | _ ->
        Utils.report_error c "Applying not a function"
    end
  | CSeq(x, c1, c2) ->
    let rec seq_ret k_ret k_eff = fun rv1 ->
      eval_cps c2 (StrMap.add x rv1 env) k_ret k_eff
    and seq_eff k_ret k_eff = fun ef ->
      let wrap_cont arg caller_ret caller_eff =
        ef.cont arg (seq_ret caller_ret caller_eff) (seq_eff caller_ret caller_eff)
      in
      k_eff { ef with cont = wrap_cont }
    in
    eval_cps c1 env (seq_ret ret_cont eff_cont) (seq_eff ret_cont eff_cont)
  | CLetRec(f, x, c1, c2) ->
    let f_clo = RRecClosure(f, x, c1, env) in
    let env' = StrMap.add f f_clo env in
    eval_cps c2 env' ret_cont eff_cont
  | COpCall(op, v) ->
    let argv = eval_value v env in
    let y = Utils.fresh_var () in
    let cont = Utils.make_node (CRet (Utils.make_node (VVar y) op v)) op v in
    let resume_cont rv' k_ret k_eff =
      eval_cps cont (StrMap.add y rv' env) k_ret k_eff
    in
    eff_cont { op_node = op; argv = argv; cont = resume_cont }
  | CHandle (v, c') ->
    begin match eval_value v env with
    | RHandler (ret_clause, op_clause_env, h_env) ->
      let rec run_ret k_ret k_eff = fun rv ->
        match ret_clause with
        | None         -> k_ret rv
        | Some (x, cr) -> eval_cps cr (StrMap.add x rv h_env) k_ret k_eff
      and run_eff k_ret k_eff = fun ef ->
        let wrap_cont arg caller_ret caller_eff =
          ef.cont arg (run_ret caller_ret caller_eff) (run_eff caller_ret caller_eff)
        in
        match find_matching_clause op_clause_env ef.op_node with
        | None ->
          k_eff { ef with cont = wrap_cont }
        | Some (x, k, ci) ->
          let env' = StrMap.add x ef.argv h_env in
          let env' = StrMap.add k (RCont wrap_cont) env' in
          eval_cps ci env' k_ret k_eff
      in
      eval_cps c' env (run_ret ret_cont eff_cont) (run_eff ret_cont eff_cont)
    | _ ->
        Utils.report_error c "Trying to handle an effect with a value that isnt a handler"
    end



let rec top_eff_cont (ef : effect_info) : comp_result =
  let Op op_name = ef.op_node.data in
  match op_name with
  | "Print" ->
      Printf.printf "%s\n%!" (string_of_rvalue ef.argv);
      ef.cont RUnit (fun rv -> Done rv) top_eff_cont
  | _ ->
      Effect ef


let init_env =
  Builtins.builtins



let eval_prog (p: program) : rvalue = 
  match eval_cps p init_env (fun rv -> Done rv) top_eff_cont with
  | Done r -> r
  | Effect _ -> Utils.report_error p "returned with unhandled effect"

  