open Ast

module StrMap = Map.Make(String)

type handler_env = (var*var*comp) StrMap.t

type rvalue = 
  | RUnit
  | RBool of bool
  | RNum of int
  | RPair of rvalue * rvalue
  | RClosure of var * comp * env
  | RHandler of (var * comp) option * handler_env * env
  | RCont of (rvalue -> ret_cont -> comp_result)

and comp_result = 
  | Done of rvalue
  | Effect of effect_info

and effect_info = {
      op_node    : op;
      argv       : rvalue;
      cont       : ret_cont;
    }

and ret_cont = rvalue -> comp_result
and eff_cont = effect_info -> comp_result

and env = rvalue StrMap.t


let rec string_of_rvalue (rv : rvalue) : string =
  match rv with
  | RUnit -> "()"
  | RBool b -> string_of_bool b
  | RNum n -> string_of_int n
  | RPair (v1, v2) ->
      Printf.sprintf "(%s, %s)" (string_of_rvalue v1) (string_of_rvalue v2)
  | RClosure _ -> "<closure>"
  | RHandler _ -> "<handler>"
  | RCont _ -> "<cont>"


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
  | VPair(v1, v2) -> RPair (eval_value v1 env, eval_value v2 env)
  | VLam(x, c) -> RClosure(x, c, env)
  | VHandler h -> transform_handler h env


let eval_binop bop rv1 rv2 c =
(*   Printf.eprintf "eval_binop: bop=%S rv1=%s rv2=%s\n%!"
    bop (string_of_rvalue rv1) (string_of_rvalue rv2); *)
  match bop, rv1, rv2 with
  | "+", RNum x, RNum y -> RNum (x+y)
  | "-", RNum x, RNum y -> RNum (x-y)
  | "*", RNum x, RNum y -> RNum (x*y)
  | "==", RNum x, RNum y -> RBool (x=y)
  | "==", RBool x, RBool y -> RBool (x=y)
  | "<>", RNum x, RNum y -> RBool (x<>y)
  | "<>", RBool x, RBool y -> RBool (x<>y)
  | _ -> Utils.report_error c "Binop"
  

let find_matching_clause (handler_env: handler_env) (op: op) = 
  let Op(op_name) = op.data in
  StrMap.find_opt op_name handler_env




let rec eval_cps (c: comp) (env: env) (ret_cont: ret_cont) (eff_cont: eff_cont) =
  match c.data with 
  | CRet v -> 
    let rv = eval_value v env in
    ret_cont rv 
  | CBinop(op, v1, v2) -> 
    let rv1 = eval_value v1 env in
    let rv2 = eval_value v2 env in
    let rv = eval_binop op rv1 rv2 c in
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
      | RCont k_fn ->
        k_fn rv2 ret_cont
      | _ ->
        Utils.report_error c "Applying not a function"
    end
  | CSeq(x, c1, c2) ->
    let ret_cont' rv1 = eval_cps c2 (StrMap.add x rv1 env) ret_cont eff_cont in
    eval_cps c1 env ret_cont' eff_cont
  | COpCall(op, v, y, cont) -> 
    let argv = eval_value v env in
    let resume_cont rv' = eval_cps cont (StrMap.add y rv' env) ret_cont eff_cont in
    eff_cont {op_node = op; argv = argv; cont=resume_cont}
  | CHandle (v, c') ->
    begin match eval_value v env with
    | RHandler (ret_clause, op_clause_env, h_env) ->
        let rec run_ret k_ret rv =
          match ret_clause with
          | None         -> k_ret rv
          | Some (x, cr) -> eval_cps cr (StrMap.add x rv h_env) k_ret eff_cont
        and run_eff k_ret ef =
          match find_matching_clause op_clause_env ef.op_node with
          | None ->
              let wrapped_resume arg caller_ret =
                match ef.cont arg with
                | Done r     -> caller_ret r
                | Effect ef2 -> run_eff caller_ret ef2
              in
              eff_cont { ef with cont = fun arg -> wrapped_resume arg k_ret }
          | Some (x, k, ci) ->
              let k_val = RCont (fun arg caller_ret ->
                match ef.cont arg with
                | Done r     -> caller_ret r
                | Effect ef2 -> run_eff caller_ret ef2
              ) in
              let env' =
                h_env
                |> StrMap.add x ef.argv
                |> StrMap.add k k_val
              in
              eval_cps ci env' k_ret eff_cont
        in
        eval_cps c' env (run_ret ret_cont) (run_eff ret_cont)
    | _ ->
        Utils.report_error c "Trying to handle an effect with a value that isnt a handler"
    end



let rec top_eff_cont (ef : effect_info) : comp_result =
  let Op op_name = ef.op_node.data in
  match op_name with
  | "print" ->
      Printf.printf "%s\n%!" (string_of_rvalue ef.argv);
      begin match ef.cont RUnit with
      | Done r -> Done r
      | Effect ef2 -> top_eff_cont ef2
      end
  | _ ->
      Effect ef

let eval_prog (p: program) : rvalue = 
  match eval_cps p StrMap.empty (fun rv -> Done rv) top_eff_cont with
  | Done r -> r
  | Effect _ -> failwith "returned with unhandled effect"