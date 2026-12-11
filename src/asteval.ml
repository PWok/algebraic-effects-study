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

and comp_result = 
  | Done of rvalue
  | Effect of {
      op_node    : op;
      arg_val    : rvalue;
      bind_y     : var;
      cont_comp  : comp;
      cont_env   : env;
    }

and env = rvalue StrMap.t


let make_node o parent = 
  {
    data = o;
    start_pos = parent.start_pos;
    end_pos = parent.end_pos;
  }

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


let eval_binop bop rv1 rv2 =
  match bop, rv1, rv2 with
  | "+", RNum x, RNum y -> RNum (x+y)
  | "-", RNum x, RNum y -> RNum (x-y)
  | _ -> failwith "eval_binop"
  

let find_matching_clause h (op: op) = 
  match h with
  | RHandler(_, handler_env, _) ->
    let Op(op_name) = op.data in
    StrMap.find_opt op_name handler_env
  | _ -> failwith "h is not a handler -- this should be unreachable"

let rec eval (c: comp) (env : env) : comp_result =
  match c.data with
  | CRet v -> Done (eval_value v env)
  | CBinop (bop, v1, v2) -> 
    let rv1 = eval_value v1 env in
    let rv2 = eval_value v2 env in
    Done(eval_binop bop rv1 rv2)
  | CSeq(x, c1, c2) ->
    let v = eval c1 env in
    begin match v with
    | Done rv -> 
        let env = StrMap.add x rv env in
        eval c2 env
    | Effect ef ->
        let data = CSeq (x, ef.cont_comp, c2) in
        Effect {
          ef with
          cont_comp = make_node data c;
          cont_env = env
        }
    end
  | CIf(v, c1, c2) ->
    let v = eval_value v env in 
    begin match v with
      | RBool true -> eval c1 env
      | RBool false -> eval c2 env
      | _ -> Utils.report_error c "Non-bool value in if condition"
    end
  | COpCall( o, v, y, cont) -> 
    Effect {
      op_node = o;
      arg_val = eval_value v env;
      bind_y = y;
      cont_comp = cont;
      cont_env = env
    }
  | CApp(v1, v2) -> 
    let rv1 = eval_value v1 env in
    let rv2 = eval_value v2 env in 
    begin match rv1 with
    | RClosure(x, c, env') ->
      let env' = StrMap.add x rv2 env' in
      eval c env'
    | _ -> Utils.report_error c "Applying not a function"
    end
  | CHandle(v, c) -> 
    let h = eval_value v env in
    let res = eval c env in 
    begin match h, res with
    | RHandler(None, _, _)         , Done _      -> res
    | RHandler(Some(x, cr), _, h_env), Done rv   -> 
        let env' = StrMap.add x rv h_env in 
        eval cr env'
    | RHandler (_, _, h_env)         , Effect ef ->
      begin match find_matching_clause h ef.op_node with
      | Some (x, cont, c_op) -> 
        let env' = StrMap.add x ef.arg_val h_env in
        let env' = StrMap.add cont (RClosure(ef.bind_y, make_node (CHandle(v, ef.cont_comp)) c, env)) env' in
        eval c_op env'
      | None -> 
        let data = CHandle(v, ef.cont_comp) in Effect {
          ef with
          cont_comp = make_node data c;                                 (* This causes v to be recompiled. Probably Effect.cont_comp should store a half-compiled continuation to avoid this *)
        }
      end
    | _ -> failwith "CHandle"
    end



let eval_prog (p: program) : rvalue = 
  match eval p StrMap.empty with
  | Done r -> r
  | Effect _ -> failwith "returned with effect"