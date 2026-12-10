%% ##################################################
%% THIS FILE CONTAINS THE ASP PROGRAM GENERATOR, CALLED ALAN
%% ##################################################

#defined direction_/3.
#defined type/2.

#defined non_datalog/0.
#defined unique_type/1.
#defined custom_max_size/1.

#show body_literal/4.

max_size(K):-
    custom_max_size(K).
max_size(K):-
    not custom_max_size(_),
    max_body(M),
    max_clauses(N),
    K = (M+1)*N.
size(N):-
    max_size(MaxSize),
    N = 2..MaxSize,
    #sum{K+1,Rule : body_size(Rule,K)} == N.
:- not size(_).

%% prohibit non-recursive 2-clause programs and enforce linear recursion (exactly 1 recursive call in clause 1)
:-
    clause(1),
    head_pred(P,A),
    #count{Vars : body_literal(1,P,A,Vars)} != 1.

head_aux(P,A):-
    head_pred(P,A).

body_aux(P,A):-
    body_pred(P,A).
body_aux(P,A):-
    head_aux(P,A).

%% ********** BASE CASE (RULE 0) **********
head_literal(0,P,A,Vars):-
    head_pred(P,A),
    head_vars(A,Vars).

1 {body_literal(0,P,A,Vars): body_aux(P,A), vars(A,Vars), not head_pred(P,A), not type_mismatch(P,Vars), not bad_body(P,A,Vars)} M :-
    max_body(M).

%% ********** RECURSIVE CASE (RULE > 0) **********
0 {head_literal(Rule,P,A,Vars): head_vars(A,Vars), head_aux(P,A)} 1:-
    Rule = 1..N-1,
    max_clauses(N).

1 {body_literal(Rule,P,A,Vars): body_aux(P,A), vars(A,Vars), not bad_body(P,A,Vars), not type_mismatch(P,Vars)} M :-
    clause(Rule),
    Rule > 0,
    max_body(M).

bad_body(P,A,Vars):-
    head_pred(P,A),
    vars(A,Vars),
    not good_vars(A,Vars).
good_vars(A,Vars1):-
    head_vars(A,Vars2),
    vars(A,Vars1),
    var_pos(V,Vars1,_),
    not var_pos(V,Vars2,_).
bad_body(P,A,Vars2):-
    num_in_args(P,1),
    head_pred(P,A),
    head_vars(A,Vars1),
    vars(A,Vars2),
    var_pos(Var,Vars1,Pos1),
    var_pos(Var,Vars2,Pos2),
    direction_(P,Pos1,in),
    direction_(P,Pos2,in).

bad_body(P,A,Vars2):-
    num_in_args(P,2),
    head_pred(P,A),
    head_vars(A,Vars1),
    vars(A,Vars2),
    Var1 < Var2,
    var_pos(Var1,Vars1,V1Pos1),
    var_pos(Var1,Vars2,V1Pos2),
    direction_(P,V1Pos1,in),
    direction_(P,V1Pos2,in),
    var_pos(Var2,Vars1,V2Pos1),
    var_pos(Var2,Vars2,V2Pos2),
    direction_(P,V2Pos1,in),
    direction_(P,V2Pos2,in).

type_mismatch(P,Vars):-
    body_aux(P,A),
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
    body_aux(P,A),
    vars(A,Vars),
    var_pos(Var,Vars,Pos),
    Var != HeadVar.


%% THERE IS A CLAUSE IF THERE IS A HEAD LITERAL
clause(C):-
    head_literal(C,_,_,_).

%% NUM BODY LITERALS OF A CLAUSE
%% TODO: IMPROVE AS EXPENSIVE
%% grounding is > c * (n choose k), where n = |Herbrand base| and k = MaxN
body_size(Rule,N):-
    clause(Rule),
    max_body(MaxN),
    N > 0,
    N <= MaxN,
    #count{P,Vars : body_literal(Rule,P,_,Vars)} == N.

%% USE VARS IN ORDER IN A CLAUSE
:-
    clause_var(C,Var1),
    Var1 > 1,
    Var2 = 1..Var1-1,
    not clause_var(C,Var2).

%% POSSIBLE VAR
var(0..N-1):-
    max_vars(N).

%% CLAUSE VAR
clause_var(C,Var):-
    head_var(C,Var).
clause_var(C,Var):-
    body_var(C,Var).

%% HEAD VAR
is_head_var(Var):-
    head_pred(_,A),
    head_vars(A,Vars),
    var_member(Var,Vars).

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


%% ##################################################
%% SIMPLE TYPE MATCHING
%% ##################################################
fixed_var_type(Var,Type):-
    head_literal(_,P,_A,Vars),
    var_pos(Var,Vars,Pos),
    pred_arg_type(P,Pos,Type).

pred_arg_type(P,Pos,Type):-
    type(P,Types),
    type_pos(Types,Pos,Type).

%% head vars are typed by the head rule below, so skip them here
var_type(C,Var,Type):-
    body_literal(C,P,_,Vars),
    var_pos(Var,Vars,Pos),
    not is_head_var(Var),
    pred_arg_type(P,Pos,Type).

var_type(C,Var,Type):-
    head_literal(C,P,_,Vars),
    var_pos(Var,Vars,Pos),
    pred_arg_type(P,Pos,Type).
:-
    clause(C),
    var(Var),
    not is_head_var(Var),
    #count{Type : var_type(C,Var,Type)} > 1.

%% ########################################
%% RECURSION
%% ########################################
%% A RECURSIVE CLAUSE MUST HAVE MORE THAN ONE BODY LITERAL
:- body_size(1,1).

%% A RECURSIVE CLAUSE CANNOT CONTAIN ALL LITERALS OF THE BASE CLAUSE
not_subsumed_by_base :-
    body_literal(0,P,A,Vars),
    not body_literal(1,P,A,Vars).
:-
    clause(1),
    not not_subsumed_by_base.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% ENSURES INPUT VARS ARE GROUND
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% direction_(P,Pos,in/out) facts are emitted statically by gen_rec.py

num_in_args(P,N):-
    direction_(P,_,_),
    #count{Pos : direction_(P,Pos,in)} == N.

%% VAR SAFE IF HEAD INPUT VAR
%% static as every clause has the same head and safe_bvar(Rule,_) is only read when clause(Rule) holds
safe_bvar(0..N-1,Var):-
    max_clauses(N),
    deffo_safe(Var).

%% VAR SAFE IF A OUTPUT VAR
safe_bvar(Rule,Var):-
    not deffo_safe(Var),
    body_literal(Rule, P, _, Vars),
    var_pos(Var, Vars, PosOut),
    direction_(P, PosOut, out),
    safe_bvar(Rule,Var2) : var_pos(Var2,Vars,Pos), direction_(P,Pos,in).

deffo_safe(Var):-
    head_pred(P,A),
    head_vars(A,Vars),
    var_pos(Var,Vars,Pos),
    direction_(P,Pos,in).
%% %% VAR SAFE IF ALL INPUT VARS ARE SAFE
%% safe_bvar(Rule,Var):-
%%     body_literal(Rule,P,_,Vars),
%%     var_member(Var,Vars),
%%     num_in_args(P,N),
%%     N > 0,
%%     #count{Pos : var_pos(Var2,Vars,Pos), direction_(P,Pos,in), safe_bvar(Rule,Var2)} == N.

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
bad_body(P,A,Vars):-
    sym_ban(P,I,J),
    body_pred(P,A),
    vars(A,Vars),
    var_pos(X,Vars,I),
    var_pos(Y,Vars,J),
    X>Y.

%% V occurs in at most one body literal of clause C; uses pair it with a body literal containing V
used_at_most_once(C, V):-
    clause(C),
    var(V),
    not is_head_var(V),
    #count{P, Vars : body_literal(C, P, _, Vars), var_member(V, Vars)} < 2.

%% TRY TO REDUCE THE NUMBER OF RULES WITH REDUNDANT LITERALS
%% the idea is to prune rules with clearly subsumed literals, e.g. h(A):- p(A,B), p(A,C), since the substitution {C->B} removes one redundant literal

:- body_literal(C,P,_,(V0,V1)),
  body_literal(C,P,_,(V0R,V1)),
  V0 != V0R,
  used_at_most_once(C,V0R).

:- body_literal(C,P,_,(V0,V1)),
  body_literal(C,P,_,(V0,V1R)),
  V1 != V1R,
  used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0R,V1,V2)),
  V0 != V0R,
  used_at_most_once(C,V0R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0,V1R,V2)),
  V1 != V1R,
  used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0,V1,V2R)),
  V2 != V2R,
  used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0R,V1R,V2)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0R,V1,V2R)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2)),
  body_literal(C,P,_,(V0,V1R,V2R)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1,V2,V3)),
  V0 != V0R,
  used_at_most_once(C,V0R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1R,V2,V3)),
  V1 != V1R,
  used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1,V2R,V3)),
  V2 != V2R,
  used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1,V2,V3R)),
  V3 != V3R,
  used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1R,V2,V3)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1,V2R,V3)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1,V2,V3R)),
  V0 != V0R, V0 != V3R, V3 != V0R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1R,V2R,V3)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1R,V2,V3R)),
  V1 != V1R, V1 != V3R, V3 != V1R, V3 != V3R,
  used_at_most_once(C,V1R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1,V2R,V3R)),
  V2 != V2R, V2 != V3R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1R,V2R,V3)),
  V0 != V0R, V0 != V1R, V0 != V2R, V1 != V0R, V1 != V1R, V1 != V2R, V2 != V0R, V2 != V1R, V2 != V2R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1R,V2,V3R)),
  V0 != V0R, V0 != V1R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V3R, V3 != V0R, V3 != V1R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0R,V1,V2R,V3R)),
  V0 != V0R, V0 != V2R, V0 != V3R, V2 != V0R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3)),
  body_literal(C,P,_,(V0,V1R,V2R,V3R)),
  V1 != V1R, V1 != V2R, V1 != V3R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2,V3,V4)),
  V0 != V0R,
  used_at_most_once(C,V0R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2,V3,V4)),
  V1 != V1R,
  used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2R,V3,V4)),
  V2 != V2R,
  used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2,V3R,V4)),
  V3 != V3R,
  used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2,V3,V4R)),
  V4 != V4R,
  used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2,V3,V4)),
  V0 != V0R, V0 != V1R, V1 != V0R, V1 != V1R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2R,V3,V4)),
  V0 != V0R, V0 != V2R, V2 != V0R, V2 != V2R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2,V3R,V4)),
  V0 != V0R, V0 != V3R, V3 != V0R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2,V3,V4R)),
  V0 != V0R, V0 != V4R, V4 != V0R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2R,V3,V4)),
  V1 != V1R, V1 != V2R, V2 != V1R, V2 != V2R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2,V3R,V4)),
  V1 != V1R, V1 != V3R, V3 != V1R, V3 != V3R,
  used_at_most_once(C,V1R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2,V3,V4R)),
  V1 != V1R, V1 != V4R, V4 != V1R, V4 != V4R,
  used_at_most_once(C,V1R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2R,V3R,V4)),
  V2 != V2R, V2 != V3R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2R,V3,V4R)),
  V2 != V2R, V2 != V4R, V4 != V2R, V4 != V4R,
  used_at_most_once(C,V2R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2,V3R,V4R)),
  V3 != V3R, V3 != V4R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2R,V3,V4)),
  V0 != V0R, V0 != V1R, V0 != V2R, V1 != V0R, V1 != V1R, V1 != V2R, V2 != V0R, V2 != V1R, V2 != V2R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V2R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2,V3R,V4)),
  V0 != V0R, V0 != V1R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V3R, V3 != V0R, V3 != V1R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2,V3,V4R)),
  V0 != V0R, V0 != V1R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V4R, V4 != V0R, V4 != V1R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2R,V3R,V4)),
  V0 != V0R, V0 != V2R, V0 != V3R, V2 != V0R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2R,V3,V4R)),
  V0 != V0R, V0 != V2R, V0 != V4R, V2 != V0R, V2 != V2R, V2 != V4R, V4 != V0R, V4 != V2R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2,V3R,V4R)),
  V0 != V0R, V0 != V3R, V0 != V4R, V3 != V0R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2R,V3R,V4)),
  V1 != V1R, V1 != V2R, V1 != V3R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2R,V3,V4R)),
  V1 != V1R, V1 != V2R, V1 != V4R, V2 != V1R, V2 != V2R, V2 != V4R, V4 != V1R, V4 != V2R, V4 != V4R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2,V3R,V4R)),
  V1 != V1R, V1 != V3R, V1 != V4R, V3 != V1R, V3 != V3R, V3 != V4R, V4 != V1R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V1R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1,V2R,V3R,V4R)),
  V2 != V2R, V2 != V3R, V2 != V4R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V2R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2R,V3R,V4)),
  V0 != V0R, V0 != V1R, V0 != V2R, V0 != V3R, V1 != V0R, V1 != V1R, V1 != V2R, V1 != V3R, V2 != V0R, V2 != V1R, V2 != V2R, V2 != V3R, V3 != V0R, V3 != V1R, V3 != V2R, V3 != V3R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V3R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2R,V3,V4R)),
  V0 != V0R, V0 != V1R, V0 != V2R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V2R, V1 != V4R, V2 != V0R, V2 != V1R, V2 != V2R, V2 != V4R, V4 != V0R, V4 != V1R, V4 != V2R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1R,V2,V3R,V4R)),
  V0 != V0R, V0 != V1R, V0 != V3R, V0 != V4R, V1 != V0R, V1 != V1R, V1 != V3R, V1 != V4R, V3 != V0R, V3 != V1R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V1R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V1R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0R,V1,V2R,V3R,V4R)),
  V0 != V0R, V0 != V2R, V0 != V3R, V0 != V4R, V2 != V0R, V2 != V2R, V2 != V3R, V2 != V4R, V3 != V0R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V0R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V0R), used_at_most_once(C,V2R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).

:- body_literal(C,P,_,(V0,V1,V2,V3,V4)),
  body_literal(C,P,_,(V0,V1R,V2R,V3R,V4R)),
  V1 != V1R, V1 != V2R, V1 != V3R, V1 != V4R, V2 != V1R, V2 != V2R, V2 != V3R, V2 != V4R, V3 != V1R, V3 != V2R, V3 != V3R, V3 != V4R, V4 != V1R, V4 != V2R, V4 != V3R, V4 != V4R,
  used_at_most_once(C,V1R), used_at_most_once(C,V2R), used_at_most_once(C,V3R), used_at_most_once(C,V4R).
