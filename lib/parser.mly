%token <string> VAR

%token LET FOR
%token HOLE

%token LAM EMPTY FUN

%token LPAREN RPAREN
%token LSQUARE RSQUARE
%token LCURL RCURL

%token SEMI COMMA PIPE COLON PERIOD

%token FORALL EXIST
%token NEG
%token IMPL EQ NEQ AND OR IN NIN

%token EOF

%right IMPL
%nonassoc COMMA
%right OR
%right AND
%nonassoc IN NIN EQ NEQ
%nonassoc NEG

%{
    open Surf
    open Surf1

    let expand_args b =
      List.fold_right (fun x acc -> E_Abs(b, x, acc))
%}


%start <Surf1.prog> prog

%%

prog:
  | ls = toplevel+ EOF { List.(fold_right (fun (x, e) acc -> E_Bind(x, e, acc)) ls (E_Var(fst (hd (List.rev ls))))) }

%inline var:
  | v=VAR { (v, $loc) }

toplevel:
  | LET; name=var; args=var*; EQ; v=expr { (name, expand_args B_Fun args v) }

%inline binder:
  | FUN    { B_Fun    }
  | FORALL { B_Forall }
  | EXIST  { B_Exist  }

(*
pat:
  | e=VAR { PAVar(e) }
*)

expr:
  | LET; name=var; args=var*; EQ; v=expr; FOR; body=expr { E_Bind(name, expand_args B_Fun args v, body) }
  | b=binder; args=var+; PERIOD; body=expr               { expand_args b args body }
  | e=expr2                                              { e }

%inline unary:
  | NEG { U_Neg }

%inline binary_prop:
  | AND  { B_And  }
  | OR   { B_Or   }
  | IMPL { B_Impl }
  | EQ   { B_Eq   }
  | IN   { B_In   }

expr2:
  | op=unary; e=expr2;            { E_Unary(op, e) }
  | e1=expr2; NEQ; e2=expr2 { E_Unary(U_Neg, E_Binary(B_Eq, e1, e2)) }
  | e1=expr2; NIN; e2=expr2 { E_Unary(U_Neg, E_Binary(B_In, e1, e2)) }
  | e1=expr2; op=binary_prop; e2=expr2 { E_Binary(op, e1, e2) }
  | es=expr3+ { List.(fold_left (fun acc x -> E_App(acc, x)) (hd es) (tl es)) }

%inline const:
  | EMPTY { C_EmptySet }

expr3:
  | c=const { E_Const(c, $loc) }
  | v=var   { E_Var(v) }
  | HOLE    { E_Hole($loc) }
  | LCURL; p=var; PIPE; phi=expr; RCURL { E_Abs(B_Compr, p, phi) }
  | LPAREN; e=expr; RPAREN { e }
