:- use_module(library(dcg/basics), [nonblank//1, eos//0, eol//0]).
:- use_module(library(pio),        [phrase_from_file/2]).

barcodes([]) --> eos, !.
barcodes([Barcode|Barcodes]) --> barcode(Barcode), barcodes(Barcodes).
barcode([]) --> eol, !.
barcode([_|Rest]) --> "?", barcode(Rest).
barcode([Atom|Rest]) --> nonblank(Code), {char_code(Atom, Code)}, barcode(Rest).

min_repeat_length(Barcode, RepeatLength) :-
  length(Barcode, BarcodeLength),
  between(1, BarcodeLength, RepeatLength),
  length(Pattern, RepeatLength),
  append(Pattern, DiffList, DiffList),
  append(Barcode, _, DiffList), !.

:- phrase_from_file(barcodes(Barcodes), '2026/input/day04.txt'),
   (
     maplist(min_repeat_length, Barcodes, Lengths),
     sum_list(Lengths, Sum),
     writeln(Sum),
     fail
   ; flatten(Barcodes, LongBarcode),
     min_repeat_length(LongBarcode, LongLength),
     writeln(LongLength)
   ),
   halt.

