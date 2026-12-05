#!/bin/sh

cat 2026/input/day01.txt | sort -n | uniq -c | sort -rn | head -n 3 | sed -e 's/.* //;$a\
**p' | dc
cat 2026/input/day01.txt | sort -n | uniq -c | sort -n | head -n 3 | sed -e 's/.* //;$a\
**p' | dc
