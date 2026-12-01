#! /usr/bin/env bash

# Postgres-specific methods for Advent of Code tooling

source "./scripts/utils.sh"

function setup {
  PG_USER="postgres"
  PG_HOST="localhost"
  mkdir -p src/postgresql/$YEAR
  SRC_FILE="src/postgresql/$YEAR/day$DAY.sql"
}

function gen_src_file_content {
  eval_template "scripts/templates/psql.txt" $SRC_FILE
}

function run_assert {
  # -A -> --no-align
  # -t -> --tuples-only
  # -q -> --quiet
  assert $(PGOPTIONS='--client-min-messages=warning' psql -h $PG_HOST -d $PG_USER -A -t -q -v ON_ERROR_STOP=1 -f $SRC_FILE)
}

# TODO:
# function lint {
# }

function run_puzzle {
  psql -h $PG_HOST -d $PG_USER -v ON_ERROR_STOP=1 -f $SRC_FILE
}
