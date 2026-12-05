#!/bin/sh

cat 2015/input/day01.txt | sed -e "s/(/1+/g;s/)/1-/g;s/\$/p/" | dc -e "0" -f-
cat 2015/input/day01.txt | sed -e "s/(/lux/g;s/)/ldx/g" | dc -e "0sf0sp[lp1+sp]si[lixlf1+sf]su[lixlf1-dsf0>e]sd[lpp3Q]se" -f-

