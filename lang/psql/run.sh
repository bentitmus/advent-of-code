#!/bin/sh

if [ $# -ne 2 ]; then
  exit 1
fi

schema="day_$1_$2"
psql postgres -tc "SELECT 1 FROM pg_database WHERE datname = 'advent_of_code'" | grep -q 1 || createdb advent_of_code
PGOPTIONS="--client-min-messages=warning" psql --quiet advent_of_code -A -t -c "CREATE SCHEMA IF NOT EXISTS $schema; SET search_path = $schema" -f $1/psql/day$2.psql
