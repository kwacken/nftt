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
    open Surf1
%}


%start <Location.loc prog> prog

%%

%inline var:
  | v=VAR { (Location.loc $loc, v) }


prog:
  | ls = toplevel+ EOF { prog_of_list ls Location.default }

toplevel:
  | LET; name=var; args=var*; EQ; e=expr { (name, mabs (Surf.Q_Fun) args e (Location.loc $loc)) }

%inline abstract:
  | FUN    { Surf.Q_Fun    }
  | FORALL { Surf.Q_Forall }
  | EXIST  { Surf.Q_Exist  }

(*
pat:
  | e=VAR { PAVar(e) }
*)

expr:
  | LET; name=var; args=var*; EQ; e=expr; FOR; body=expr { bind name (mabs (Surf.Q_Fun) args e (Location.loc ($loc(e)))) body (Location.loc $loc) }
  | b=abstract; args=var+; PERIOD; body=expr             { mabs b args body (Location.loc $loc) }
  | e=expr2                                              { e }

%inline unary:
  | NEG { Surf.U_Neg }

%inline binary_prop:
  | AND  { Surf.B_And  }
  | OR   { Surf.B_Or   }
  | IMPL { Surf.B_Impl }
  | EQ   { Surf.B_Eq   }
  | IN   { Surf.B_In   }

expr2:
  | op=unary; e=expr2;                 { unary op e (Location.loc $loc) }
  | e1=expr2; NEQ; e2=expr2            { unary U_Neg (binary (Surf.B_Eq) e1 e2 (Location.loc $loc)) (Location.loc $loc) }
  | e1=expr2; NIN; e2=expr2            { unary U_Neg (binary (Surf.B_In) e1 e2 (Location.loc $loc)) (Location.loc $loc) }
  | e1=expr2; op=binary_prop; e2=expr2 { binary op e1 e2 (Location.loc $loc) }
  | es=expr3+                          { mapp (List.hd es) (List.tl es) (Location.loc $loc)  }

%inline const:
  | EMPTY { Surf.C_EmptySet }

expr3:
  | c=const { const c (Location.loc $loc) }
  | v=VAR   { var v (Location.loc $loc) }
  | HOLE    { hole (Location.loc $loc) }
  | LCURL; p=var; PIPE; phi=expr; RCURL { abs (Surf.Q_Compr) p phi (Location.loc $loc) }
  | LPAREN; e=expr; RPAREN { e }
