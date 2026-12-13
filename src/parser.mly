%token <string> IDENT CIDENT
%token <string> STRING
%token <int> NUM
%token RETURN HANDLER WITH HANDLE LET REC IN IF THEN ELSE FUN PERFORM
%token PLUS MINUS MULT NEQ CARET
%token TRUE FALSE
%token EQ 
%token ARROW BAR
%token LPAREN RPAREN 
// %token LBRACE RBRACE
%token SEMICOLON COMMA SEMISEMI
%token EOF

%start <Ast.program> program

%nonassoc IN ELSE HANDLE
%right ARROW
%nonassoc EQ
%nonassoc NEQ
%left CARET
%left PLUS MINUS
%left MULT


%{

open Ast
open Utils



let return_unit c = 
  let v = {
    data = VUnit;
    start_pos = c.end_pos;
    end_pos = c.end_pos
  }
  in
  let cret = {
    data = CRet v;
    start_pos = c.end_pos;
    end_pos = c.end_pos
  }
  in {
    data = CSeq("_", c, cret);
    start_pos = c.start_pos;
    end_pos = c.end_pos
  }

let desugar_binop (c1 : comp) (bop : value) (c2 : comp) : comp_data =
  let x1 = fresh_var () in
  let x2 = fresh_var () in
  let f  = fresh_var () in
  let x1_node = make_node (VVar x1) c1 c1 in
  let x2_node = make_node (VVar x2) c2 c2 in
  let f_node  = make_node (VVar f) c1 bop in
  CSeq (x1, c1,
    make_node (CSeq (x2, c2,
      make_node (CSeq (f,
        make_node (CApp (bop, x1_node)) c1 bop,
        make_node (CApp (f_node, x2_node)) c1 c2
      )) c1 c2
    )) c1 c2
  )


type global_def = 
  | DSeq of var * comp 
  | DLetRec of var * var * comp
  | DComp of comp


let make_seq (defs: global_def list) (u: comp) = 
  List.fold_right (
    fun def acc ->
      match def with
      | DComp c ->
        let x = ignore_var () in
        make_node (CSeq(x, c, acc)) c acc
      | DSeq(x, c) ->
        make_node (CSeq(x, c, acc)) c acc
      | DLetRec(f, x, c) ->
        make_node (CLetRec(f, x, c, acc)) c acc
    ) defs u

;;

let desugar_let (args: var node list) c1 = 
  let body = List.fold_right (fun arg acc -> 
    make_node (CRet(
      make_node (VLam(arg.data, acc)) arg arg
    )) arg arg
    ) args c1
  in
  body

let desugar_toplevel_let (args: var node list) c1 = 
  let body = List.fold_right (fun arg acc -> 
    make_node (CRet(
      make_node (VLam(arg.data, acc)) arg arg
    )) arg arg
    ) args c1
  in
  body

%}

%%

%inline
node(data):
  | data=data {
      { data      = data;
        start_pos = $startpos;
        end_pos   = $endpos;
      }
    }
  ;

program:
  | defs=structure {
      let v = { data = VUnit; start_pos = $endpos; end_pos = $endpos } in
      let u = make_node (CRet v) v v in
      make_seq defs u
    }
  ;


structure:
  | c=comp s=structure_tail { DComp(c) :: s }
  | s=structure_tail   { s }
  ;
structure_tail:
  | LET x=IDENT EQ c1=comp s=structure_tail { DSeq(x, c1) :: s }
  | LET x=IDENT args=nonempty_list(node(arg)) EQ c1=comp s=structure_tail { (DSeq(x, desugar_toplevel_let args c1)) :: s }
  | LET REC f=IDENT x=IDENT EQ c1=comp s=structure_tail { DLetRec(f, x, c1) :: s }
  | LET REC f=IDENT x=IDENT args=nonempty_list(node(arg)) EQ c1=comp s=structure_tail { DLetRec(f, x, desugar_toplevel_let args c1) :: s }
  | SEMISEMI s=structure { s }
  | EOF                  { [] }
  ;

/* program:
  | c = comp EOF { return_unit c } */

arg:
  | x=IDENT { x }
  ;

comp:
  | c = node(comp_data) { c }
  ;

comp_data:
  | c = comp_open_data { c }
  | c = comp_closed_data { c }
  | b = binop_term_data { b }
  ;

/* TODO:  sugared application */
comp_open_data:
  | RETURN v=value { CRet(v) }
  | WITH v=value HANDLE c=comp { CHandle(v, c) }
  | LET x=IDENT EQ c1=comp IN c2=comp { CSeq(x, c1, c2) }
  | LET x=IDENT args=nonempty_list(node(arg)) EQ c1=comp IN c2=comp { CSeq(x, desugar_let args c1, c2) }
  | LET REC f=IDENT x=IDENT EQ c1=comp IN c2=comp { CLetRec(f, x, c1, c2) }
  | LET REC f=IDENT x=IDENT args=nonempty_list(node(arg)) EQ c1=comp IN c2=comp { CLetRec(f, x, desugar_let args c1, c2) }
  | IF v=value THEN c1=comp ELSE c2=comp { CIf(v, c1, c2) }
  ;

comp_closed_data:
  | PERFORM LPAREN o=op  v=value RPAREN { COpCall(o, v) }
  | PERFORM o=op { COpCall(o, make_node (VUnit) o o ) }
  | v1=node(value_simple_data) v2=node(value_simple_data) { CApp(v1, v2) }
  | LPAREN c=comp_data RPAREN { c }
  ;

binop_term_data:
  | c1 = node(binop_term_data) bop = node(binop) c2 = node(binop_term_data) {
      desugar_binop c1 bop c2
    }
  | c1 = node(binop_operand_data) bop = node(binop) c2 = node(binop_term_data) {
      desugar_binop c1 bop c2
    }
  | c1 = node(binop_term_data) bop = node(binop) c2 = node(binop_operand_data) {
      desugar_binop c1 bop c2
    }
  | c1 = node(binop_operand_data) bop = node(binop) c2 = node(binop_operand_data) {
      desugar_binop c1 bop c2
    }
  ;

binop_operand_data:
  | v = node(value_simple_data) { CRet v }
  | c = comp_closed_data { c }
  ;

value:
  | v = node(value_data) { v }
  ;

value_data:
  | FUN x=IDENT ARROW c=comp { VLam(x, c) }
  | v = value_simple_data { v }

value_simple_data:
  | LPAREN RPAREN { VUnit }
  | TRUE          { VBool true }
  | FALSE         { VBool false }
  | n = NUM       { VNum n }
  | x = IDENT     { VVar x }
  | s = STRING    { VStr s }
  | LPAREN h = handler RPAREN { VHandler h }
  | LPAREN v = value_data RPAREN { v } 
  | LPAREN v1 = value COMMA v2=value RPAREN { VPair(v1, v2) } 
  ;


handler:
  | h = node(handler_data) { h }
  ;

handler_data:
  | HANDLER cl1 = handler_ret_clause cls = list(handler_op_clause) { HRetHandler(cl1, cls) }
  | HANDLER cls=nonempty_list(handler_op_clause) { HHandler(cls) }
  ;

handler_ret_clause:
  | BAR RETURN x=IDENT ARROW c=comp { (x, c) }
  ;

handler_op_clause:
  | BAR o=op LPAREN x=IDENT SEMICOLON k=IDENT RPAREN ARROW c=comp { (o, x, k, c) }
  ;

op: 
  | o=node(op_data) { o }
  ;

op_data:
  | x = CIDENT { Op x }
  ;


%inline
binop:
  | PLUS     { VVar "+"  }
  | MINUS    { VVar "-"  }
  | MULT     { VVar "*"  }
  | EQ       { VVar "="  }
  | NEQ      { VVar "<>" }
  | CARET    { VVar "^"  }
  ;