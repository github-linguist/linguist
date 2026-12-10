% Clause bodies in a few common layouts.
:- dynamic visited/1.

ancestor(X, Y) :-
    parent(X, Y).
ancestor(X, Y) :-
    parent(X, Z),
    ancestor(Z, Y).

sibling(X,Y):-parent(P,X),parent(P,Y),X\==Y.

abs_value(X, Y) :- X < 0, !, Y is -X.
abs_value(X, X).
