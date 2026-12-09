%%%%%%%%%% EXAMPLE LOADING %%%%%%%%%%
:- dynamic
    neg_index/2.

% No transaction/1: a load error aborts Popper, so partial facts are never used.
% transaction/1 cost ~1.3x load time on 7.2M negatives. A caller that recovers
% from load errors can query transaction(load_example_file(Path)) instead.
load_example_file(Path) :-
    setup_call_cleanup(open(Path, read, Stream),
                       read_examples(Stream, 0, 0),
                       close(Stream)).

read_examples(Stream, PosId, NegId) :-
    read_term(Stream, Example, []),
    (   Example == end_of_file
    ->  true
    ;   ground(Example), Example = pos(Atom), callable(Atom)
    ->  assertz(pos_index(PosId, Atom)),
        NextPosId is PosId + 1,
        read_examples(Stream, NextPosId, NegId)
    ;   ground(Example), Example = neg(Atom), callable(Atom)
    ->  assert_neg_example(NegId, Atom),
        NextNegId is NegId - 1,
        read_examples(Stream, PosId, NextNegId)
    ;   domain_error(ground_example_fact, Example)
    ).

example_counts(NumPos, NumNeg) :-
    (predicate_property(pos_index(_, _), number_of_clauses(NumPos)) -> true ; NumPos = 0),
    predicate_property(neg_index(_, _), number_of_clauses(NumNeg)).

assert_neg_example(Id, Atom) :-
    assertz(neg_index(Id, Atom)),
    Atom =.. [_Predicate | Args],
    NegFact =.. [neg_fact | Args],
    assertz(NegFact).

%%%%%%%%%% EXAMPLE TESTING %%%%%%%%%%

% test_ex/1 is defined by tester.py at startup (one static clause, with or
% without a time limit), so no per-call check for a timeout is needed.

pos_covered(Xs):-
    findall(ID, (pos_index(ID,Atom),test_ex(Atom)), Xs).

neg_covered(Xs):-
    findall(ID, (neg_index(ID,Atom),test_ex(Atom)), Xs).

inconsistent:-
    neg_index(_,Atom),
    test_ex(Atom),!.

sat:-
    pos_index(_,Atom),
    test_ex(Atom),!.

covers_at_least_k_pos(K):-
    Counter = counter(0),
    pos_index(_,Atom),
    once(test_ex(Atom)),
    arg(1, Counter, N0),
    N is N0 + 1,
    ((N>=K -> true,!);
    (nb_setarg(1, Counter, N),
    fail)).

succeeds_k_times(Goal,Body,Times):-
    Counter = counter(0),
    Goal,
    once(Body),
    arg(1, Counter, N0),
    N is N0 + 1,
    ((N>=Times -> true,!);
    (nb_setarg(1, Counter, N),
    fail)).

findfirstn(N, Template, Goal_0, Instances) :-
   findall(Template, call_firstn(Goal_0, N), Instances).

call_firstn(Goal_0, N) :-
   N + N mod 1 >= 0, % ensures that N >=0 and N is an integer
   call_nth(Goal_0, Nth),
   ( Nth == N -> ! ; true ).

%% ==========

find_pos_covered(RuleStr, S) :-
    term_string((Head :- Body), RuleStr),
    findall(ID, (pos_index(ID, Head), (Body -> true)), S).

find_neg_covered(RuleStr, S) :-
    term_string((Head :- Body), RuleStr),
    findall(ID, (neg_index(ID, Head), (Body -> true)), S).

find_neg_firstn(K, RuleStr, S) :-
    term_string((Head :- Body), RuleStr),
    findfirstn(K, ID, (neg_index(ID, Head), (Body -> true)), S).

pos_succeeds_k(RuleStr, K) :-
    term_string((Head :- Body), RuleStr),
    succeeds_k_times(pos_index(_ID, Head), Body, K).

assert_clauses(ClausesStr) :-
    setup_prog,
    term_string(Clauses, ClausesStr),
    forall(member(C, Clauses), assertz(C)).

with_prog(ClausesStr, Goal) :-
    setup_call_cleanup(assert_clauses(ClausesStr), Goal, cleanup_prog).

% Wraps term_string+redundant_literal so the parsed list (with unbound vars)
% never surfaces to Python as an output variable.
redundant_literal_str(S) :-
    term_string(L, S),
    redundant_literal(L).

%% ========== REDUNDANCY CHECKS ==========

subsumes(C,D) :- \+ \+ (copy_term(D,D2), numbervars(D2,0,_), subset(C,D2)).

subset([], _D).
subset([A|B], D):-
    member(A, D),
    subset(B,D).

redundant_literal(C1):-
    select(_,C1,C2),
    subsumes(C1,C2),
    !.


%%%%%%%%%% UNUSED CODE %%%%%%%%%%
% Nothing in Popper calls these (checked against all Python query strings
% and the other .pl files).

%% get_pos(S):-
%%     findall(K, pos_index(K, _Atom), S).

%% ex_index(ID,Atom):-
%%     current_predicate(pos_index/2),
%%     pos_index(ID,Atom).
%% ex_index(ID,Atom):-
%%     current_predicate(neg_index/2),
%%     neg_index(ID,Atom).

%% neg_uncovered(Xs):-
%%     findall(ID, (neg_index(ID,Atom),\+test_ex(Atom)), Xs).

%% is_more_inconsistent(Xs):-
%%     neg_index(Id,Atom),
%%     \+member(Id,Xs),
%%     test_ex(Atom),!.

%% covers_any(Xs,Id):-
%%     member(Id,Xs),
%%     neg_index(Id,Atom),
%%     test_ex(Atom),
%%     %% writeln(Id),
%%     !.

%% prog1_covers(Atom):-
%%     Atom =.. [_|T],
%%     List2 = [prog1|T],
%%     Atom2 =..List2,
%%     call(Atom2).

%% prog2_covers(Atom):-
%%     Atom =.. [_|T],
%%     List2 = [prog2|T],
%%     Atom2 =..List2,
%%     call(Atom2).

%% covers_more:-
%%     neg_index(_,Atom),
%%     prog2_covers(Atom),
%%     \+prog1_covers(Atom),!.

%% covers_at_least_k:-
%%     pos_index(_,Atom),
%%     test_ex(Atom),!.

%% non_functional:-
%%     pos_index(_, Atom),
%%     non_functional(Atom),!.

%% redundant_clause(P1):-
%%     select(C1,P1,P2),
%%     member(C2,P2),
%%     subsumes(C1,C2),!.

%% %% TODO: ADD MEANINGFUL COMMENT
%% find_redundant_rule(P1,K1,K2):-
%%     select(K1-C1,P1,P2),
%%     member(K2-C2,P2),
%%     subsumes(C1,C2),!.

%% subsumes2(C,D) :- \+ \+ (copy_term(D,D2), numbervars(D2,0,_), writeln(D2),subset(C,D2)).

%% subsumes2(A,B):-
%%     subsumes(A,B),
%%     writeln(asda),
%%     writeln(A),
%%     writeln(B),
%%     \+ subsumes(B,A).

%% subsumes2(A,B):-
%%     subsumes(A,B),
%%     subsumes(B,A),
%%     length(A,N1),
%%     length(B,N2),
%%     writeln(asda-N1-N2),
%%     writeln(A),
%%     writeln(B),
%%     %% writeln(N1-N2),
%%     N1 =< N2.

%% subsumes2(A,B):-
%%     subsumes(A,B),
%%     subsumes(B,A),
%%     length(A,N1),
%%     length(B,N2),
%%     writeln(asda-N1-N2),
%%     writeln(A),
%%     writeln(B),
%%     %% writeln(N1-N2),
%%     N1 < N2.

%% %% TODO: ADD MEANINGFUL COMMENT
%% reduce_theory(P1,K2):-
%%     %% writeln(P1),
%%     %% writeln(P2),
%%     reduce_theory_(P1,P2),
%%     findall(K, member(K-_,P2), K2).

%% reduce_theory_(P1,P2):-
%%     select(K1-C1,P1,P3),
%%     member(K2-C2,P3),
%%     subsumes(C1,C2),!,
%%     %% writeln(asda),
%%     %% writeln(C1),
%%     %% writeln(C2),
%%     %% subsumes2(C2,C1),!,
%%     %% writeln(K1-K2),
%%     reduce_theory_(P3,P2).

%% reduce_theory_(P1,P1).

%% tmp(S, Inconsistent):-
%%     pos_covered(S),
%%     (inconsistent -> Inconsistent=true; Inconsistent=false).
