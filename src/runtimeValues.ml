open Ast

module StrMap = Map.Make(String)

type handler_env = (var*var*comp) StrMap.t

type rvalue = 
  | RUnit
  | RBool of bool
  | RNum of int
  | RString of string
  | RPair of rvalue * rvalue
  | RClosure of var * comp * env
  | RRecClosure of string * string * comp * env
  | RMetaFunc of (rvalue -> rvalue)
  | RHandler of (var * comp) option * handler_env * env
  | RCont of resume_cont

and comp_result = 
  | Done of rvalue
  | Effect of effect_info

and effect_info = {
      op_node    : op;
      argv       : rvalue;
      cont       : resume_cont;
    }

and ret_cont = rvalue -> comp_result
and eff_cont = effect_info -> comp_result
and resume_cont = rvalue -> ret_cont -> eff_cont -> comp_result

and env = rvalue StrMap.t

let rec string_of_rvalue (rv : rvalue) : string =
  match rv with
  | RUnit -> "()"
  | RBool b -> string_of_bool b
  | RNum n -> string_of_int n
  | RString s -> "\"" ^ s ^ "\""
  | RPair (v1, v2) ->
      Printf.sprintf "(%s, %s)" (string_of_rvalue v1) (string_of_rvalue v2)
  | RClosure _ -> "<closure>"
  | RRecClosure _ -> "<rec closure>"
  | RMetaFunc _ -> "<meta function>"
  | RHandler _ -> "<handler>"
  | RCont _ -> "<cont>"
