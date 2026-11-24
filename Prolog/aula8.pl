% Sort (+L,?Sorted) remove duplicados
% Length (?L,?N)
% Append (?L1, ?L2, ?L) -> Haskell (++)
% Member (?X, ?L) -> Haskell elem

% 3. b) Implement del_one(+Elem, +List1, ?List2), which deletes the
% first occurrence of Elem from List1, resulting in List2

del_one(X,[X|T],T).
del_one(X,[H|T],[H|T1]):-
    del_one(X,T,T1).

del_one2(X,L,L1):-
    append(Prefix,[X|Suffix],L),
    append(Prefix,Suffix,L1).

use_module(library(lists)).
% select(?X, ?L, ?Rest) -> del_one
% append(?LL, ?L) -> Haskell concat
% select(?X, ?XList, ?Y, ?YList) -> replace
% reverse(?L, ?R)
% sumlist(+L, ?Sum)
% nth0(?N, ?L, ?X) -> Haskell (!!)

% implementing reverse, 2 ways

rev([],[]).
rev([X|T],LInv):-
    rev(T,TInv),
    append(TInv,[X],LInv).

revA(L,LInv):-
    revA_aux(L,[],LInv).

revA_aux([],Acc,Acc).
revA_aux([H|T],Acc,LInv):-
    revA_aux(T,[H|Acc],LInv).

my_length([],0).
my_length([_|T],N):-
    my_length(T,N1),
    N is 1+N1.

list_append([],L,L).
list_append([H1|T1],L2,[H1|Res1]):-
    list_append(T1,L2,Res1).

list_nth(0,[H|_],H).
list_nth(N,[_|T],E):-
    N1 is N-1,
    list_nth(N1,T,E).

list_nth2(N,L,H):-
    append(A,[H|_],L),
    length(A,N).
