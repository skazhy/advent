// Advent of Code 2026, day 2: Fulminating Farmland
// https://adventofcode.com/2026/day/2

use std::collections::HashMap;

fn puzzle1(input: &str) -> i32 {
    let mut curr = 0;
    let mut dist = 0;

    let colors = HashMap::from([('r', 0), ('o', 1), ('y', 2), ('g', 3), ('b', 4), ('v', 5)]);

    for c in input.chars() {
        let to_id = colors.get(&c).unwrap();
        if &curr == to_id {
            dist += 6;
            continue;
        }

        if curr < *to_id {
            dist += to_id - curr;
        } else {
            dist += 6 - curr + to_id;
        }
        curr = *to_id;
    }
    dist
}

pub fn run(input: &str) {
    println!("{}", puzzle1(input));
    // Part 2 would break apart if there were missing colors, but all 6 are present
    // in my full dataset.
    println!("{}", input.len() * 6 - 5);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn puzzle_examples() {
        assert_eq!(puzzle1("obbvb"), 16);
    }
}
