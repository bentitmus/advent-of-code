#!/usr/bin/env python3
from functools import reduce
from itertools import accumulate
from math import copysign

def rotate(current, rotation):
  sign = copysign(1, rotation)
  rotated = (current[0] % (sign * 100)) + rotation
  return (int(rotated % 100), int((sign * rotated) / 100))

print(tuple(map(sum, zip(*[
  (1 if value[0] == 0 else 0, value[1])
  for value in accumulate(
    [(-1 if rotstr[0] == "L" else 1) * int(rotstr[1:])
     for rotstr in [line.rstrip() for line in open('2025/input/day01.txt')]
    ],
    rotate,
    initial=(50, 0))
]))))

