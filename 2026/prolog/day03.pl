:- use_module(library(dcg/basics), [eos//0, eol//0]).
:- use_module(library(pio),        [phrase_from_file/2]).

% DCG for input file to get a list of tree positions
trees --> trees(0), !.
trees(_) --> eos, !.
trees(Row) --> line(Row, 0), !, {NewRow is Row + 1}, trees(NewRow).
line(_, _) --> eol, !.
line(Row, Column) --> ".", {NewColumn is Column + 1}, line(Row, NewColumn).
line(Row, Column) --> "#", {assert(tree(Row, Column)), NewColumn is Column + 1}, line(Row, NewColumn).

grid_square :-
  tree(R1, C1),
  tree(R1, C2), C2 > C1,
  R2 is R1 + (C2 - C1),
  tree(R2, C1),
  tree(R2, C2).

rotated_square :-
  % trees are clockwise around the square
  tree(R1, C1),
  tree(R2, C2), R2 >= R1, C2 > C1,
  Side1 is C2 - C1,
  Side2 is R2 - R1,
  R3 is R2 + Side1,
  C3 is C2 - Side2,
  tree(R3, C3),
  R4 is R1 + Side1,
  C4 is C1 - Side2,
  tree(R4, C4).

number_of_squares(Type, N) :-
  findall(1, Type, L),
  length(L, N).

:- phrase_from_file(trees, '2026/input/day03.txt'),
   number_of_squares(grid_square, N1),
   writeln(N1),
   number_of_squares(rotated_square, N2),
   writeln(N2),
   halt.

