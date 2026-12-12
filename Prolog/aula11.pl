source_or_dest(N):-
    flight(N,_,_,_,_,_).

source_or_dest(N):-
    flight(_,N,_,_,_,_).

find_all_nodes(L):-
    setof(N,source_or_dest(N),L).

adj(Na,Nb,F):-
    flight(Na,Nb,_,F,_,_).

find_flights(Ni,Nf,Fs):-
    dfs([Ni],Nf,Fs).

dfs([Nf|_],Nf,[]).
dfs([Na|T],Nf,[F|Fs]):-
    adj(Na,Nb,F),
    \+member(Nb,[Na|T]),
    dfs([Nb,Na|T],Nf,Fs).


double(X,Y):-
    Y is X*2.

map(_,[],[]).
map(Pred,[X|T1],[Y|T2]):-
    Goal =.. [Pred,X,Y],
    call(Goal),
    map(Pred,T1,T2).

sum(A,B,S):-
    S is A+B.

dif(A,B,S):-
    S is A-B.

foldl(_,Start,[],Start).
foldl(Pred,Start,[H|T],Final):-
    Goal =.. [Pred,Start,H,Res],
    call(Goal),
    foldl(Pred,Res,T,Final).

foldr(_,Start,[],Start).
foldr(Pred,Start,[H|T],Res):-
    foldr(Pred,Start,T,Final),
    Goal =.. [Pred,H,Final,Res],
    call(Goal).

even(A):-
    mod(A,2)==0.

take_while(_,[],[],[]).
take_while(Pred,[H|List],[],[H|List]):-
    Goal =.. [Pred,H],
    \+call(Goal).
take_while(Pred,[H|List],[H|Front],Back):-
    Goal =.. [Pred,H],
    call(Goal),
    take_while(Pred,List,Front,Back).
