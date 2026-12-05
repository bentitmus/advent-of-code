#!/bin/sh

cat 2026/input/day01.txt | jq -s '
    group_by(.)
  | [.[] | { v: .[0], c: length }]
  | sort_by(.c)
  | [.[] | .v]
  | .[-1] * .[-2] * .[-3],
    .[0] * .[1] * .[2]'
