-- Advent of Code 2026, day 1: Dusty Shed
-- https://adventofcode.com/2026/day/1

CREATE TABLE IF NOT EXISTS aoc2026_1 (
  box_id integer NOT NULL
);

\copy aoc2026_1 FROM './resources/2026/day1.txt';


-- There is no `create aggregate if not exists`
DO $$ BEGIN
CREATE AGGREGATE product(integer) ( SFUNC = int4mul, STYPE = integer );
EXCEPTION
  WHEN duplicate_function THEN NULL;
END $$;

SELECT product(box_id) FROM (
  SELECT box_id, count(*) c
  FROM aoc2026_01
  GROUP BY box_id
  ORDER BY c DESC
  LIMIT 3);

SELECT product(box_id) FROM (
  SELECT box_id, count(*) c
  FROM aoc2026_01
  GROUP BY box_id
  ORDER BY c ASC 
  LIMIT 3);
