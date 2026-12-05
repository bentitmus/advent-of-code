:- use_module(library(dcg/basics), [integer//1, eos//0, eol//0]).
:- use_module(library(pio),        [phrase_from_file/2]).

instr_list --> "[", instr, "]", (" ", instr_list ; eol, eos, !).
instr --> "bksp", { assertz(button(Value, NewValue) :- bksp(Value, NewValue)) }.
instr --> "oct", { assertz(button(Value, NewValue) :- oct(Value, NewValue)) }.
instr --> "*", integer(Number), { assertz(button(Value, NewValue) :- mul(Number, Value, NewValue)) }.
instr --> "/", integer(Number), { assertz(button(Value, NewValue) :- div(Number, Value, NewValue)) }.
instr --> integer(Number), "->", integer(Replacement), { assertz(button(Value, NewValue) :- chg(Number, Replacement, Value, NewValue)) }.
instr --> integer(Number), { assertz(button(Value, NewValue) :- num(Number, Value, NewValue)) }.

num(Number, Value, NewValue) :- Value < 1000, NewValue is Value * 10 + Number, !.
num(_, Value, Value).
mul(Number, Value, NewValue) :- NewValue is Value * Number, NewValue < 10000, !.
mul(_, Value, Value).
div(Number, Value, NewValue) :- NewValue is Value // Number.
replace(_, _, [], []).
replace(O, R, [O|T], [R|T2]) :- replace(O, R, T, T2).
replace(O, R, [H|T], [H|T2]) :- H \= O, replace(O, R, T, T2).
chg(Number, Replacement, Value, NewValue) :- 
  number_chars(Number, [NumberChar|_]),
  number_chars(Replacement, [ReplacementChar|_]),
  number_chars(Value, ValueChars),
  replace(NumberChar, ReplacementChar, ValueChars, NewValueChars),
  number_chars(NewValue, NewValueChars), !.
oct(0, 0) :- !.
oct(Value, NewValue) :- Div is Value // 8, Rem is Value rem 8, oct(Div, NewBase), NewValue is NewBase * 10 + Rem, NewValue < 10000, !.
oct(Value, Value).
bksp(Value, NewValue) :- NewValue is Value // 10.

iterate(Values, NewValues, Sum) :-
  maplist([Start, Ends]>>findall(Value, button(Start, Value), Ends),
          Values,
          NewValuesList),
  flatten(NewValuesList, FlattenedValues),
  sort(FlattenedValues, NewValues),
  sum_list(NewValues, Sum).

part1(Sum) :-
  iterate([0], L1, _),
  iterate(L1, L2, _),
  iterate(L2, _, Sum).

part2(Values, PrevSum, Sum) :-
  iterate(Values, NewValues, NewSum),
  (
     NewSum > PrevSum
  -> part2(NewValues, NewSum, Sum)
  ;  Sum = NewSum
  ).
part2(Sum) :- part2([0], 0, Sum).

:- phrase_from_file(instr_list, '2026/input/day05.txt'),
   part1(Part1Sum),
   writeln(Part1Sum),
   part2(Part2Sum),
   writeln(Part2Sum),
   halt.

