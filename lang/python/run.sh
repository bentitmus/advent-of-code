#!/bin/sh

if [ $# -ne 2 ]; then
  exit 1
fi

python3 $1/python/day$2.py
