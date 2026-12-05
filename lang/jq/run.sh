#!/bin/sh

if [ $# -ne 2 ]; then
  exit 1
fi

bash $1/jq/day$2.sh
