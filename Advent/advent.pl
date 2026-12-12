/*
Consider a knowledge made up of children (child/3 predicate), who made a wishlist of toys for this Christmas.
Each child as a home city. The toys in the wish list are ordered in decreasing order of preference.

Each toy has a price, given by the toy/2 predicate.

The santa_list/2 predicate indicates, for each month whether each child was nice or naughty.

The edge/2 predicate indicates which pairs of cities are closeby (they form an undirected, disconnected graph).
*/

% child(ChildName,Wishlist,CityName)
child(asdrubal,['Nintendo Switch','RC car'],porto).
child(bruno,['Teddy bear','Nintendo Switch'],coimbra).
child(clara,['Xylophone','Water gun'],porto).
child(daniel,['Teddy bear'],gondomar).
child(elsa,['Teddy bear'],lisbon).
child(frank,['RC car', 'Xylophone'],braga).
child(sofia,['RC car','Teddy bear','Dart board'],sofia).

:- dynamic toy/2.

% toy(ToyName,Price)
toy('Nintendo Switch',250).
toy('RC car',35).
toy('Teddy bear',15).
toy('Xylophone',28).
toy('Water gun',30).
toy('Dart board',12).

% santa_list(Month,[Child-NiceOrNaughty])
santa_list(january,[asdrubal-nice,bruno-naughty,clara-nice,daniel-naughty,elsa-nice,frank-naughty,sofia-nice]).
santa_list(february,[asdrubal-nice,bruno-nice,clara-nice,daniel-naughty,elsa-nice,frank-nice,sofia-nice]).
santa_list(march,[asdrubal-nice,bruno-nice,clara-nice,daniel-naughty,elsa-nice,frank-nice,sofia-nice]).
santa_list(april,[asdrubal-nice,bruno-naughty,clara-naughty,daniel-naughty,elsa-nice,frank-nice,sofia-nice]).
% ...

% edge(City1,City2)
edge(porto,gondomar).
edge(braga,porto).
edge(coimbra,lisbon).


% DAY 0  | Implement cheap_toy(?ToyName), which succeeds if ToyName exists and costs less or equal than 20€. 

cheap_toy(ToyName):-
    toy(ToyName,P),
    P=<20.


%DAY 1 | Implement same_name_as_city(?Child), which suceeds if the child named Child has the same name as their hometown.
% B, the other ones work because of unification, while B tries to make an operation with a variable that was not instantiated yet

same_name_as_city(C):-
    child(C,_,C).

%DAY 2 | Implement n_wishes(?Child,?N), which succeeds if Child has exactly N items in their wishlist.
% D | A has length 4, sort(A,B) will sort A but also remove the duplicate 3, making the length of B 3.
% Since A and B have different lengths, then length(A,N), length(B,N) is going to fail, since it needs both lists to have the same length.
n_wishes(Child, N):-
    child(Child,List,_),
    length(List,N).

%DAY 3 | Implement was_naughty(?Month,?Child), which succeeds if Child was naughty during month Month.
%B | 2 is false because the time complexity depends on the first list, not the sencond list
was_naughty(Month,Child):-
    santa_list(Month,L),
    was_naughty_aux(Month,Child,L).

was_naughty_aux(_,Child,[Child-naughty|_]).
was_naughty_aux(_,Child,[_|T]):-
    was_naughty_aux(_,Child,T).


%DAY 4 | Implement count_n_naughty(?Month,?N), which succeeds if there where exactly N naughty children in month Month.
%D | All of statements are true
count_n_naughty2(Month,N):-
    santa_list(Month,L),
    count_n_naughty_aux(L,N).

count_n_naughty_aux([],0).
count_n_naughty_aux([_-nice|Tail],Res):-
    count_n_naughty_aux(Tail,Res).
count_n_naughty_aux([_-naughty|Tail],Res):-
    count_n_naughty_aux(Tail,Res1),
    Res is 1+Res1.

count_n_naughty(Month,N):-
    santa_list(Month,L),
    del_n_naughty(L,N,Res),
    \+append(_,[_-naughty|_],Res).

del_naughty(L,Res):-
    append(Start,[_-naughty|T],L),
    append(Start,T,Res).

del_n_naughty(L,0,L).
del_n_naughty(L,N,R):-
    N>0,
    del_naughty(L,Res),
    N1 is N-1,
    del_n_naughty(Res,N1,R).

%DAY 5 | Implement most_expensive_toy(?Toy), which succeeds if Toy is the toy with the highest price (or each of the toys with the highest price, in case of a tie).
%E | the query means seperates the list [1,2,3,2,1,4] in 2 parts, A and B, and succeeds if there's no number in A bigger than any number in B. Possible solutions:
% A = [] B=[1,2,3,2,1,4]
% A = [1] B=[2,3,2,1,4]
% A = [1,2,3,2,1] B=[4]
% A = [1,2,3,2,1,4] B=[]

most_expensive_toy(Toy):-
    toy(Toy,P),
    \+((
        toy(_,P1),
        P1>P
    )).

% DAY 6 | Implement common_toys(?Child1,?Child2,?Toys), which succeeds if Toys is a list of all the toys common in the wishlists of Child1 and Child2.
% Any order of the Toys list will be accepted, but it cannot contain duplicates.

% A | the cut is red, since the last predicate will never be executed
% C? | predY will fail if the lists have different length, I am not sure if this is what "works with lists of any length" means

commontoys(Child1,Child2,Toys):-
    child(Child1,T1,),
    child(Child2,T2,_),
    common_toys_acc(T1,T2,[],Toys).

common_toysacc([],,Acc,Acc).
common_toys_acc([H|T],List2,Acc,Toys):-
    member(H,List2),
    common_toys_acc(T,List2,[H|Acc],Toys).
common_toys_acc([H|T],List2,Acc,Toys):-
    +member(H,List2),
    common_toys_acc(T,List2,Acc,Toys).

% DAY 7 | Implement was_naughty_twice(+Child), which succeeds if Child was naughty in at least two different months.
% Note that the predicate should only succeed at most once!

%E | the cut is green and it does not do anything, so it doesn't improve the temporal performance

was_naughty_twice(Child):-
    was_naughty_twice_rec(Child,[],0),
    !.

was_naughty_twicerec(,_,2).
was_naughty_twice_rec(Child,Months,Acc):-
    santa_list(M,L),
    +member(M,Months),
    member(Child-naughty,L),
    Acc1 is Acc+1,
    was_naughty_twice_rec(Child,[M|Months],Acc1).
