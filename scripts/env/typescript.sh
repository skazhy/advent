#! /usr/bin/env bash

# TypeScript-specific methods for Advent of Code tooling

source "./scripts/utils.sh"

function setup {
  mkdir -p src/typescript/$YEAR
  SRC_FILE="src/typescript/$YEAR/day$DAY.ts"
}

function gen_src_file_content {
  eval_template "scripts/templates/typescript.txt" $SRC_FILE
}

function run_assert {
  assert $(bun $SRC_FILE)
}

# TODO:
# function lint {
#  black $SRC_FILE src/python/helpers.py
#}

function run_puzzle {
  bun $SRC_FILE
}
