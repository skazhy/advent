// Advent of Code 2026, day 3: Foggy Forest
// https://adventofcode.com/2026/day/3

use std::cmp;
use std::collections::HashSet;

fn is_square(grid: &HashSet<(usize, usize)>, x: usize, y: usize, width: usize, deg: usize) -> bool {
    grid.contains(&(x + width - deg, y + deg))
        && grid.contains(&(x - deg, y + width - deg))
        && grid.contains(&(x + width - (2 * deg), y + width))
}

fn puzzle1(grid: &HashSet<(usize, usize)>, maxlen: usize) -> i32 {
    let mut squares = 0;
    for (x, y) in grid.iter() {
        let max_square = cmp::min(maxlen - x, maxlen - y);
        for width in 1..max_square + 1 {
            if is_square(grid, *x, *y, width, 0) {
                squares += 1;
            }
        }
    }
    squares
}

fn puzzle2(grid: &HashSet<(usize, usize)>, maxlen: usize) -> i32 {
    let mut squares = 0;
    for (x, y) in grid.iter() {
        // Square can be rotated to the left of (x,y), so pick the biggest possible value.
        let max_square = cmp::max(maxlen - x, maxlen - y);
        for width in 1..max_square + 1 {
            for deg in 0..width {
                if *x + width < deg || *x < deg || *y + width < deg {
                    continue;
                }
                if is_square(grid, *x, *y, width, deg) {
                    squares += 1;
                }
            }
        }
    }
    squares
}

pub fn run(input: &str) {
    let mut grid = HashSet::new();
    let mut maxlen = 0;

    for line in input.lines() {
        for (x, c) in line.chars().enumerate() {
            if c == '#' {
                grid.insert((x, maxlen));
            }
        }
        maxlen += 1;
    }

    println!("{}", puzzle1(&grid, maxlen));
    println!("{}", puzzle2(&grid, maxlen));
}
