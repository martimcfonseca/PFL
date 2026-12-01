
list_replace_one(X, Y, List1, List2):-
    append(L1,[X|L2],List1),
    append(L1,[Y|L2],List2).


list_replace_one2(X,Y,[X|L],[Y|L]).
list_replace_one2(X,Y,[A|L1],[A|L2]):-
    list_replace_one2(X,Y,L1,L2).

list_repeated(X,List):-
    append(_,[X|L2],List),
    append(_,[X|_],L2).

list_repeated2(X,List):-
    list_repeated2_aux(X,List,0).

list_repeated2_aux(_,_,2).
list_repeated2_aux(X,[X|List],Acc):-
    Acc1 is Acc+1,
    list_repeated2_aux(X,List,Acc1).
list_repeated2_aux(X,[_|List],Acc):-
    list_repeated2_aux(X,List,Acc).


list_before(First,Second,List):-
    append(_,[First|L],List),
    append(_,[Second,_],L).

list_after(Value,[Value|List],List).
list_after(Value,[_|L],_):-
    list_after(Value,L,L).

print_n(0,_).
print_n(N,S):-
    N > 0,
    write(S),
    N1 is N-1,
    print_n(N1,S).

read_number(X):-
    read_number_aux(0,false,X).
read_number_aux(Acc,_,X):-
    get_code(C),
    C >= 48,
    C =< 57,
    !,
    Acc1 is 10*Acc + (C-48),
    read_number_aux(Acc1,true,X).
read_number_aux(X,true,X).

read_until_between(Min,Max,Value):-
    repeat,
    read_number(Value),
    Value >= Min,
    Value =< Max.

print_text(Text, Symbol, Padding):-
    write(Symbol),
    print_n(Padding,' '),
    write(Text),
    print_n(Padding,' '),
    write(Symbol).


tree(N):-
    tree_aux(N,0).
tree_aux(N,N):-
    N1 is N-1,
    print_n(N1,' '),
    write('*'),
    print_n(N1,' ').
tree_aux(Initial,Level):-
    Padding is (Initial-Level-1),
    Num is (2 * Level + 1),
    print_n(Padding,' '),
    print_n(Num, '*'),
    print_n(Padding, ' '),
    write('\n'),
    Level1 is Level+1,
    tree_aux(Initial,Level1).
