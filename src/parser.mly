%token <string> IDENT
%token <int> NUM
%token RETURN HANDLER WITH HANDLE DO IN IF THEN ELSE FUN PERFORM
%token PLUS MINUS MULT DOUBLEEQ NEQ
%token TRUE FALSE
%token EQ 
%token ARROW BAR
%token LPAREN RPAREN 
// %token LBRACE RBRACE
%token SEMICOLON COMMA DOT
%token EOF

%start <Ast.program> program

%right ARROW 

%left SEMICOLON
//%right COMMA
%nonassoc EQ 
%left  PLUS MINUS


%{

open Ast

let fresh_var= 
  let r = ref 0 in
  fun () -> incr r; "#var" ^ string_of_int !r

let make_node data start tail = 
  {
    data = data;
    start_pos = start.start_pos;
    end_pos = tail.end_pos;
  }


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

/* program:
  | defs=list(node(def)) u=node(eof) { make_seq defs u }
  ; */

program:
  | c = comp EOF { return_unit c }

def:
  | DO x=IDENT EQ c1=comp IN c2=comp { CSeq(x, c1, c2) }
  ;

comp:
  | c = node(comp_data) { c }
  ;

comp_data:
  | RETURN v=value { CRet(v) }
  | PERFORM o=op LPAREN v=value SEMICOLON y=IDENT DOT c=comp RPAREN { COpCall(o, v, y, c) }
  | WITH v=value HANDLE c=comp { CHandle(v, c) }
  | d = def { d }
  | IF v=value THEN c1=comp ELSE c2=comp { CIf(v, c1, c2) }
  | v1=value v2=value {CApp(v1, v2)}
  | c = comp_simple_data { c } 
  ;


comp_simple_data:
  | LPAREN c=comp_data RPAREN { c }
  | v1 = value bop=node(binop) v2 = value {
    let var0 = fresh_var () in
    let var0_node = make_node (VVar var0) v1 bop in 
    CSeq( var0, 
      make_node (CApp(bop, v1)) v1 bop,
      make_node (CApp ( var0_node, v2)) bop v2
    )
  }
  ;



value:
  | v = node(value_data) { v }
  ;

value_data:
  | LPAREN RPAREN { VUnit }
  | TRUE  { VBool true }
  | FALSE { VBool false }
  | n = NUM { VNum n }
  | x = IDENT { VVar x }
  | FUN x=IDENT ARROW c=comp { VLam(x, c) }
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
  | x = IDENT { Op x }
  ;


%inline
binop:
  | PLUS     { VVar "+"  }
  | MINUS    { VVar "-"  }
  | MULT     { VVar "*"  }
  | DOUBLEEQ { VVar "==" }
  | NEQ      { VVar "<>" }
