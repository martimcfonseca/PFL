class(pfl, t, '2 Tue', 15, 2).
class(pfl, tp, '2 Tue', 10.5, 2).
class(lbaw, t, '3 Wed', 10.5, 2).
class(lbaw, tp, '3 Wed', 8.5, 2).
class(ipc, t, '4 Thu', 14.5, 1.5).
class(ipc, tp, '4 Thu', 16, 1.5).
class(fsi, t, '1 Mon', 10.5, 2).
class(fsi, tp, '5 Fri', 8.5, 2).
class(rc, t, '5 Fri', 10.5, 2).
class(rc, tp, '1 Mon', 8.5, 2).

course_classes(UC,Classes):-
    findall(Day/Time-Type,class(UC,Type,Day,Time,_),Classes).

same_day(UC1, UC2):-
    findall(Day,(class(UC1,_,Day,_,_),class(UC2,_,Day,_,_)),[_|_]).

% a more generic version of same_day 
same_day2(UC1,UC2):-
    bagof(Day,(CT1,T1,Dur1,CT2,T2,Dur2)^(class(UC1,CT1,Day,T1,Dur1),class(UC2,CT2,Day,T2,Dur2)),[_|_]),
    UC1\=UC2.

schedule:-
    setof(Day-Time-UC-Type-Dur,class(UC,Type,Day,Time,Dur),L),
    print_schedule(L).

print_schedule([]).
print_schedule([D-T-UC-Type-Dur|UCs]):-
    format('~a (~a) - ~a ~2f (~2f) ~N',[UC,Type,D,T,Dur]),
    print_schedule(UCs).

person(joao).
person(maria).

print_people:-
    person(X),
    write(X),nl,
    fail.
print_people.
