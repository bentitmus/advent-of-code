% Advent of Code 2025 - Day 1
:- use_module(library(dcg/basics)).

% DCG for input file to get a list of rotations
rotations([])                   --> eos, !.
rotations([Rotation|Rotations]) --> rotation(Rotation), rotations(Rotations).

rotation(Rotation) --> "L", integer(PositiveRotation), {Rotation is -1 * PositiveRotation}, eol.
rotation(Rotation) --> "R", integer(Rotation), eol.

rotate(Current, Rotation, Next, Zeros) :-
  Sign is sign(Rotation),
  Rotated is (Current mod (Sign * 100)) + Rotation,
  Next is Rotated mod 100,
  Zeros is (Sign * Rotated) // 100.

process_rotations(FinalZerosCount, AllZerosCount) :-
  phrase_from_file(rotations(Rotations), '2025/input/day01.txt'),
  scanl([Rotation, (Current, _), (Next, Zeros)]>>rotate(Current, Rotation, Next, Zeros), Rotations, (50, 0), AppliedRotations),
  partition([(0, _)]>>true, AppliedRotations, FinalZeros, _),
  length(FinalZeros, FinalZerosCount),
  foldl([(_, Value), Acc, Ret]>>plus(Value, Acc, Ret), AppliedRotations, 0, AllZerosCount).

:- process_rotations(FinalZerosCount, AllZerosCount),
   writeln(FinalZerosCount),
   writeln(AllZerosCount),
   halt.

