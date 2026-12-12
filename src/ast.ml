(** Abstract syntax tree of a parsed program *)

(** Node of AST, that contains additional information about the location. *)
type 'a node = {
  data      : 'a;
  start_pos : Lexing.position;
  end_pos   : Lexing.position
}

(** Variables are represented as strings *)
type var = string

type opname = string

(** Computations. Each node stores additional information about the location
 * in the source, just to be able to produce better error messages. *)
type comp = comp_data node
and comp_data =
  | CRet    of value
  | COpCall of op * value
  | CSeq    of var * comp * comp
  | CLetRec of var * var * comp * comp
  | CIf     of value * comp * comp
  | CApp    of value * value
  | CHandle of value * comp


and value = value_data node 
and value_data = 
  | VUnit
  | VBool    of bool
  | VNum     of int
  | VStr     of string
  | VVar     of var
  | VLam     of var * comp
  | VPair    of value * value
  | VHandler of handler

and handler = handler_data node 
and handler_data = 
  | HRetHandler of (var * comp) * ( handler_clause list)  
  | HHandler of  handler_clause list

and handler_clause = (op * var * var * comp)

and op = op_data node
and op_data =
  | Op of opname;; 

(** Complete programs. They are just computations in our case *)
type program = comp
