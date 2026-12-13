open RuntimeValues

type _ operand =
  | Int_op : int operand
  | Str_op : string operand
  | Bool_op : bool operand
  | Unit_op : unit operand

let match_operand : type a. a operand -> rvalue -> a option = fun op v ->
  match op, v with
  | Int_op, RNum n -> Some n
  | Str_op, RString s -> Some s
  | Bool_op, RBool b -> Some b
  | Unit_op, RUnit -> Some ()
  | _ -> None

let wrap_result : type a. a operand -> a -> rvalue = fun op v ->
  match op with
  | Int_op -> RNum v
  | Str_op -> RString v
  | Bool_op -> RBool v
  | Unit_op -> RUnit

let expected_name : type a. a operand -> string = function
  | Int_op -> "int"
  | Str_op -> "string"
  | Bool_op -> "bool"
  | Unit_op -> "unit"

let bin_op (type a) (op_kind : a operand) name (f : a -> a -> a) =
  (name, RMetaFunc (fun x -> RMetaFunc (fun y ->
    match match_operand op_kind x, match_operand op_kind y with
    | Some a, Some b -> wrap_result op_kind (f a b)
    | _ -> Utils.report_error_no_pos "builtins error -- applied a builtin to ill-typed value"
  )))

let string_of (type a) (op_kind : a operand) name (to_str : a -> string) =
  (name, RMetaFunc (fun x ->
    match match_operand op_kind x with
    | Some v -> RString (to_str v)
    | None ->
        Utils.report_error_no_pos
          "builtins error -- applied %s to not-%s (%s)"
          name (expected_name op_kind) (string_of_rvalue x)
  ))

let cmp_op name op =
  (name, RMetaFunc (fun n -> RMetaFunc (fun m -> RBool (op n m))))

let pair_op name pick =
  (name, RMetaFunc (fun x ->
    match x with
    | RPair (a, b) -> pick a b
    | _ ->
        Utils.report_error_no_pos
          "builtins error -- applied %s to not-pair (%s)"
          name (string_of_rvalue x)
  ))

let parse_str name parse wrap =
  (name, RMetaFunc (fun x ->
    match x with
    | RString s ->
        (try wrap (parse s)
         with _ ->
           Utils.report_error_no_pos
             "builtins error -- %s failed on \"%s\"" name s)
    | _ ->
        Utils.report_error_no_pos
          "builtins error -- applied %s to not-string (%s)"
          name (string_of_rvalue x)
  ))

let builtins = StrMap.of_list [
  bin_op Int_op "+" ( + );
  bin_op Int_op "-" ( - );
  bin_op Int_op "*" ( * );
  bin_op Str_op "^" ( ^ );

  cmp_op "=" ( = );
  cmp_op "<>" ( <> );

  pair_op "fst" (fun a _ -> a);
  pair_op "snd" (fun _ b -> b);

  string_of Int_op "string_of_int" string_of_int;
  string_of Unit_op "string_of_unit" (fun () -> "()");
  string_of Bool_op "string_of_bool" string_of_bool;
  string_of Str_op "string_of_string" Fun.id;

  parse_str "int_of_string" int_of_string (fun n -> RNum n);
  parse_str "bool_of_string" bool_of_string (fun b -> RBool b);
]