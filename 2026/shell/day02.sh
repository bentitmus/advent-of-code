#!/bin/sh

# Part 1
processed=$(cat 2026/input/day02.txt | gsed -E "
  s/^o?y?g?b?v?\B//g
  s/ro?y?g?b?v?\B/r/g
  s/oy?g?b?v?\B/o/g
  s/yg?b?v?\B/y/g
  s/gb?v?\B/g/g
  s/bv?\B/b/g")
base=$(expr 6 \* \( $(echo $processed | wc -m) - 2 \))
lasttwo=$(echo $processed | sed -E "s/.*(..)$/\1/" | tr "roygbv" "012345" | sed -E "s/(.)(.)/\2 \1-p/" | dc)
expr $base + $lasttwo

# Part 2
expr 6 \* \($(cat 2026/input/day02.txt | wc -m) - 2 \) + 1

