#!/bin/sh

function header()
{
  cat <<HEADER
(set-logic QF_ALRA)

(declare-datatypes ((Vector 0)) (
  ( (vector (x Real) (y Real)) )))
(define-fun at ((name Vector) (value Vector)) Bool
  (and (= (x name) (x value)) (= (y name) (y value)))) 
(define-fun offset ((first Vector) (second Vector) (offset Vector)) Bool
  (and (= (x first) (+ (x second) (x offset))) (= (y first) (+ (y second) (y offset)))))
(define-fun between ((name Vector) (first Vector) (second Vector)) Bool
  (and (= (* (x name) 2) (+ (x first) (x second))) (= (* (y name) 2) (+ (y first) (y second)))))

HEADER
}

function consts()
{
  cat 2026/input/day07.txt |
    sed -E 's/ is at.*//g;s/ is between ([[:alpha:]]+) and /\n\1\n/g;s/ is .+ from /\n/g' |
    sort | uniq |
    sed -E 's/^/(declare-const /;s/$/ Vector)/'
}

function asserts()
{
  cat 2026/input/day07.txt | nl | sed -E '
s/([[:digit:]]+)[[:space:]]+([[:alpha:]]+) is at ([[:digit:]]+),([[:digit:]]+)/(assert (! (at \2 (vector \3 \4)) :named n\1))/
s/([[:digit:]]+)[[:space:]]+([[:alpha:]]+) is \+?([-[:digit:]]+),\+?([-[:digit:]]+) from ([[:alpha:]]+)/(assert (! (offset \2 \5 (vector \3 \4)) :named n\1))/
s/([[:digit:]]+)[[:space:]]+([[:alpha:]]+) is between ([[:alpha:]]+) and ([[:alpha:]]+)/(assert (! (between \2 \3 \4) :named n\1))/
'
}

function footer()
{
  cat <<FOOTER
(check-sat)
(get-value (SHOVEL X))
FOOTER
}

function output()
{
  header
  consts
  asserts
  footer
}

output | z3 -smt2 -in | sed -En 's/.*\(vector (.*)\.0 (.*)\.0.*/\1,\2/p'

