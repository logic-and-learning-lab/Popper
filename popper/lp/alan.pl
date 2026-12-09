%% ##################################################
%% THIS FILE CONTAINS THE ASP PROGRAM GENERATOR, CALLED ALAN
%% ##################################################

#defined direction_/3.
#defined type/2.
#defined non_datalog/0.
#defined unique_type/1.

#show body_literal/4.

%% V occurs in at most one body literal; uses pair it with a body literal containing V
used_at_most_once(V):-
    var(V),
    not head_var(_, V),
    #count{P, Vars : body_literal(_, P, _, Vars), var_member(V, Vars)} < 2.

at_most(N) :-
    max_body(M),
    N = 1..M-1,
    #count{P,Vars : body_literal(0,P,_,Vars)} <= N.

:- max_body(M),
    N = 1..M-2,
    at_most(N),
    not at_most(N+1).

%% ********** BASE CASE (RULE 0) **********
head_literal(0,P,A,Vars):-
    head_pred(P,A),
    head_vars(A,Vars).

1 { body_literal(0,P,A,Vars) :
    body_pred(P,A),
    vars(A,Vars),
    not bad_body(P,Vars),
    not type_mismatch(P,Vars) } M :- max_body(M).

type_mismatch(P,Vars):-
    body_pred(P,A),
    vars(A,Vars),
    var_pos(Var,Vars,Pos),
    pred_arg_type(P,Pos,T1),
    fixed_var_type(Var,T2),
    T1 != T2.

%% unique_type(T): the head's T variable is the only variable of type T in a clause
%% so every body argument of type T must be that variable
type_mismatch(P,Vars):-
    pred_arg_type(P,Pos,T),
    unique_type(T),
    fixed_var_type(HeadVar,T),
    body_pred(P,A),
    vars(A,Vars),
    var_pos(Var,Vars,Pos),
    Var != HeadVar.

%% THERE IS A CLAUSE IF THERE IS A HEAD LITERAL
clause(C):-
    head_literal(C,_,_,_).

%% USE VARS IN ORDER IN A CLAUSE
:-
    head_pred(_,A),
    body_var(C,Var1),
    Var1 > A,
    Var2 = A..Var1-1,
    not body_var(C,Var2).

%% POSSIBLE VAR
var(0..N-1):-
    max_vars(N).

%% CLAUSE VAR (kept for bias files that reference clause_var/2)
clause_var(C,Var):-
    head_var(C,Var).

clause_var(C,Var):-
    body_var(C,Var).

%% HEAD VAR
head_var(C,Var):-
    head_literal(C,_,_,Vars),
    var_member(Var,Vars).

%% BODY VAR
body_var(C,Var):-
    body_literal(C,_,_,Vars),
    var_member(Var,Vars).

%% VAR IN A TUPLE OF VARS
var_member(Var,Vars):-
    var_pos(Var,Vars,_).

%% ##################################################
%% BIAS CONSTRAINTS
%% ##################################################
%% DATALOG
:-
    not non_datalog,
    head_var(Rule,Var),
    not body_var(Rule,Var).

%% MUST BE CONNECTED
head_connected(C,Var):-
    head_var(C,Var).
head_connected(C,Var1):-
    head_literal(C,_,A,_),
    Var1 >= A,
    head_connected(C,Var2),
    body_literal(C,_,_,Vars),
    var_member(Var1,Vars),
    var_member(Var2,Vars),
    Var1 != Var2.
:-
    head_literal(C,_,A,_),
    Var >= A,
    body_var(C,Var),
    not head_connected(C,Var).

fixed_var_type(Var, Type):-
    head_literal(_, P, _A, Vars),
    var_pos(Var, Vars, Pos),
    pred_arg_type(P, Pos, Type).

pred_arg_type(P, Pos, Type):-
    type(P, Types),
    type_pos(Types, Pos, Type).

var_type(C, Var, Type):-
    body_literal(C,P,_,Vars),
    var_pos(Var,Vars,Pos),
    pred_arg_type(P, Pos, Type).

var_type(C, Var, Type):-
    clause(C),
    fixed_var_type(Var, Type).

%% A variable has at most one type. Two types imply the variable occurs in the clause,
%% so the guard uses the facts clause/1 and var/1 rather than clause_var/2
%% head vars have fixed types, and type_mismatch already stops a body literal giving one another type
:-
    clause(C),
    var(Var),
    not head_var(_,Var),
    #count{Type : var_type(C,Var,Type)} > 1.

deffo_safe(Var):-
    head_pred(P,A),
    head_vars(A,Vars),
    var_pos(Var,Vars,Pos),
    direction_(P,Pos,in).

%% VAR SAFE IF HEAD INPUT VAR
safe_bvar(Rule,Var):-
    clause(Rule),
    deffo_safe(Var).

%% an output var is safe if all input vars are safe
safe_bvar(Rule,Var):-
    not deffo_safe(Var),
    body_literal(Rule, P, _, Vars),
    var_pos(Var, Vars, PosOut),
    direction_(P, PosOut, out),
    safe_bvar(Rule,Var2) : var_pos(Var2,Vars,Pos), direction_(P,Pos,in).

:-
    direction_(_,_,_),
    body_var(Rule,Var),
    not safe_bvar(Rule,Var).

%% %% ==========================================================================================
%% %% BK BIAS CONSTRAINTS
%% %% ==========================================================================================
%% IDEAS FROM THE PAPER:
%% Learning logic programs by discovering where not to search. A. Cropper and C. Hocquette. AAAI23.

%% symmetry bans from bkcons.py
#defined sym_ban/3.
bad_body(P,Vars):-
    sym_ban(P,I,J),
    body_pred(P,A),
    vars(A,Vars),
    var_pos(X,Vars,I),
    var_pos(Y,Vars,J),
    X>Y.

%% TRY TO REDUCE THE NUMBER OF RULES WITH REDUNDANT LITERALS
%% the idea is to prune rules with clearly subsumed literals, e.g. h(A):- p(A,B), p(A,C), since the substitution {C->B} removes one redundant literal

:- body_literal(_,P,_,(V0,V1)),
  body_literal(_,P,_,(V0R,V1)),
  V0 != V0R,
  used_at_most_once(V0R).

:- body_literal(_,P,_,(V0,V1)),
  body_literal(_,P,_,(V0,V1R)),
  V1 != V1R,
  used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0R,V1,V2)),
  V0 != V0R,
  used_at_most_once(V0R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0,V1R,V2)),
  V1 != V1R,
  used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0,V1,V2R)),
  V2 != V2R,
  used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0R,V1R,V2)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(V0R), used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0R,V1,V2R)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(V0R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2)),
  body_literal(_,P,_,(V0,V1R,V2R)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(V1R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1,V2,V3)),
  V0 != V0R,
  used_at_most_once(V0R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1R,V2,V3)),
  V1 != V1R,
  used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1,V2R,V3)),
  V2 != V2R,
  used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1,V2,V3R)),
  V3 != V3R,
  used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1R,V2,V3)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(V0R), used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1,V2R,V3)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(V0R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1,V2,V3R)),
  V0 != V0R, V0 != V3R, V3 != V0R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1R,V2R,V3)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(V1R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1R,V2,V3R)),
  V1 != V1R, V1 != V3R, V3 != V1R, V3 != V3R,
  used_at_most_once(V1R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1,V2R,V3R)),
  V2 != V2R, V2 != V3R, V3 != V2R, V3 != V3R,
  used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1R,V2R,V3)),
  V0 != V0R, V0 != V1R, V0 != V2R, V1 != V0R, V1 != V1R, V1 != V2R, V2 != V0R, V2 != V1R, V2 != V2R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1R,V2,V3R)),
  V0 != V0R, V0 != V1R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V3R, V3 != V0R, V3 != V1R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0R,V1,V2R,V3R)),
  V0 != V0R, V0 != V2R, V0 != V3R, V2 != V0R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V2R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3)),
  body_literal(_,P,_,(V0,V1R,V2R,V3R)),
  V1 != V1R, V1 != V2R, V1 != V3R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2,V3,V4)),
  V0 != V0R,
  used_at_most_once(V0R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2,V3,V4)),
  V1 != V1R,
  used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2R,V3,V4)),
  V2 != V2R,
  used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2,V3R,V4)),
  V3 != V3R,
  used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2,V3,V4R)),
  V4 != V4R,
  used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2,V3,V4)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(V0R), used_at_most_once(V1R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2R,V3,V4)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(V0R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2,V3R,V4)),
  V0 != V0R, V0 != V3R, V3 != V0R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2,V3,V4R)),
  V0 != V0R, V0 != V4R, V4 != V0R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2R,V3,V4)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(V1R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2,V3R,V4)),
  V1 != V1R, V1 != V3R, V3 != V1R, V3 != V3R,
  used_at_most_once(V1R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2,V3,V4R)),
  V1 != V1R, V1 != V4R, V4 != V1R, V4 != V4R,
  used_at_most_once(V1R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2R,V3R,V4)),
  V2 != V2R, V2 != V3R, V3 != V2R, V3 != V3R,
  used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2R,V3,V4R)),
  V2 != V2R, V2 != V4R, V4 != V2R, V4 != V4R,
  used_at_most_once(V2R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2,V3R,V4R)),
  V3 != V3R, V3 != V4R, V4 != V3R, V4 != V4R,
  used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2R,V3,V4)),
  V0 != V0R, V0 != V1R, V0 != V2R, V1 != V0R, V1 != V1R, V1 != V2R, V2 != V0R, V2 != V1R, V2 != V2R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V2R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2,V3R,V4)),
  V0 != V0R, V0 != V1R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V3R, V3 != V0R, V3 != V1R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2,V3,V4R)),
  V0 != V0R, V0 != V1R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V4R, V4 != V0R, V4 != V1R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2R,V3R,V4)),
  V0 != V0R, V0 != V2R, V0 != V3R, V2 != V0R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V2R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2R,V3,V4R)),
  V0 != V0R, V0 != V2R, V0 != V4R, V2 != V0R, V2 != V2R, V2 != V4R, V4 != V0R, V4 != V2R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V2R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2,V3R,V4R)),
  V0 != V0R, V0 != V3R, V0 != V4R, V3 != V0R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V3R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2R,V3R,V4)),
  V1 != V1R, V1 != V2R, V1 != V3R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2R,V3,V4R)),
  V1 != V1R, V1 != V2R, V1 != V4R, V2 != V1R, V2 != V2R, V2 != V4R, V4 != V1R, V4 != V2R, V4 != V4R,
  used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2,V3R,V4R)),
  V1 != V1R, V1 != V3R, V1 != V4R, V3 != V1R, V3 != V3R, V3 != V4R, V4 != V1R, V4 != V3R, V4 != V4R,
  used_at_most_once(V1R), used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1,V2R,V3R,V4R)),
  V2 != V2R, V2 != V3R, V2 != V4R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(V2R), used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2R,V3R,V4)),
  V0 != V0R, V0 != V1R, V0 != V2R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V2R, V1 != V3R, V2 != V0R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V3R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2R,V3,V4R)),
  V0 != V0R, V0 != V1R, V0 != V2R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V2R, V1 != V4R, V2 != V0R, V2 != V1R, V2 != V2R, V2 != V4R, V4 != V0R, V4 != V1R, V4 != V2R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1R,V2,V3R,V4R)),
  V0 != V0R, V0 != V1R, V0 != V3R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V3R, V1 != V4R, V3 != V0R, V3 != V1R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V1R, V4 != V3R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V1R), used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0R,V1,V2R,V3R,V4R)),
  V0 != V0R, V0 != V2R, V0 != V3R, V0 != V4R, V2 != V0R, V2 != V2R, V2 != V3R, V2 != V4R, V3 != V0R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(V0R), used_at_most_once(V2R), used_at_most_once(V3R), used_at_most_once(V4R).

:- body_literal(_,P,_,(V0,V1,V2,V3,V4)),
  body_literal(_,P,_,(V0,V1R,V2R,V3R,V4R)),
  V1 != V1R, V1 != V2R, V1 != V3R, V1 != V4R, V2 != V1R, V2 != V2R, V2 != V3R, V2 != V4R, V3 != V1R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V1R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(V1R), used_at_most_once(V2R), used_at_most_once(V3R), used_at_most_once(V4R).
