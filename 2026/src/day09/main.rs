use std::collections::{HashMap, HashSet};
use std::mem;
use std::str::FromStr;

fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    // println!("part 2: {} {}", part2(example), part2(input));
}

#[derive(Copy, Clone, Eq, PartialEq)]
enum Dir {
    Up,
    Down,
    Left,
    Right,
}

impl Dir {
    fn vert(&self) -> bool {
        match self {
            Dir::Up => true,
            Dir::Down => true,
            Dir::Left => false,
            Dir::Right => false,
        }
    }

    fn connects_from(b: u8, from: Self) -> bool {
        match b {
            b'|' => from.vert(),
            b'-' => !from.vert(),
            b'F' => from == Self::Left || from == Self::Up,
            b'L' => from == Self::Left || from == Self::Down,
            b'7' => from == Self::Right || from == Self::Up,
            b'J' => from == Self::Right || from == Self::Down,
            _ => false,
        }
    }
}

fn part1(input: &str) -> u64 {
    let mut grid = input
        .lines()
        .map(|s| s.as_bytes().to_vec())
        .collect::<Vec<_>>();

    let n = grid.len() as isize;
    let m = grid[0].len() as isize;

    let mut candidates = vec![(0, 0), (0, m - 1), (n - 1, 0), (n - 1, m - 1)];
    for i in 0..n {
        for j in 0..m {
            if grid[i as usize][j as usize] != b'#' {
                candidates.push((i, j));
            }
        }
    }

    let is_blocked = |grid: &Vec<Vec<u8>>, i: isize, j: isize, dir: Dir| {
        i < 0
            || j < 0
            || i >= n
            || j >= m
            || grid[i as usize][j as usize] != b'.'
                && !Dir::connects_from(grid[i as usize][j as usize], dir)
    };
    let connects_to = |grid: &Vec<Vec<u8>>, i: isize, j: isize, dir: Dir| {
        i >= 0 && j >= 0 && i < n && j < m && Dir::connects_from(grid[i as usize][j as usize], dir)
    };

    for i in 0..n {
        for j in 0..m {
            print!("{}", grid[i as usize][j as usize] as char);
        }
        println!();
    }
    while let Some((i, j)) = candidates.pop() {
        if i < 0 || j < 0 || i >= n || j >= m {
            continue;
        }
        // println!("{i} {j}");

        match grid[i as usize][j as usize] {
            b'#' => {}
            b'.' => {
                if is_blocked(&grid, i - 1, j, Dir::Up) && is_blocked(&grid, i, j - 1, Dir::Left) {
                    grid[i as usize][j as usize] = b'F';
                } else if is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'7';
                } else if is_blocked(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                {
                    grid[i as usize][j as usize] = b'L';
                } else if is_blocked(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'J';
                    // connects up
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && connects_to(&grid, i, j - 1, Dir::Left)
                {
                    grid[i as usize][j as usize] = b'J';
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && connects_to(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'L';
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && connects_to(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'|';
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'|';
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'L';
                } else if connects_to(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'J';

                // connects down
                } else if connects_to(&grid, i + 1, j, Dir::Down)
                    && connects_to(&grid, i, j - 1, Dir::Left)
                {
                    grid[i as usize][j as usize] = b'7';
                } else if connects_to(&grid, i + 1, j, Dir::Down)
                    && connects_to(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'F';
                } else if connects_to(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'|';
                } else if connects_to(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                {
                    grid[i as usize][j as usize] = b'F';
                } else if connects_to(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                {
                    grid[i as usize][j as usize] = b'7';

                // connects left
                } else if connects_to(&grid, i, j - 1, Dir::Left)
                    && connects_to(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'-';
                } else if connects_to(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'-';
                } else if connects_to(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'7';
                } else if connects_to(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'J';

                // connects right
                } else if connects_to(&grid, i, j + 1, Dir::Right)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'-';
                } else if connects_to(&grid, i, j + 1, Dir::Right)
                    && is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                {
                    grid[i as usize][j as usize] = b'F';
                } else if connects_to(&grid, i, j + 1, Dir::Right)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                    && is_blocked(&grid, i, j - 1, Dir::Left)
                {
                    grid[i as usize][j as usize] = b'L';
                } else if is_blocked(&grid, i - 1, j, Dir::Up)
                    && is_blocked(&grid, i + 1, j, Dir::Down)
                {
                    grid[i as usize][j as usize] = b'-';
                } else if is_blocked(&grid, i, j - 1, Dir::Left)
                    && is_blocked(&grid, i, j + 1, Dir::Right)
                {
                    grid[i as usize][j as usize] = b'|';
                }
                let mut push_if_not_blocked = |i, j, dir: Dir| {
                    if !is_blocked(&grid, i, j, dir) {
                        candidates.push((i, j));
                    }
                };
                // if we changed something
                if grid[i as usize][j as usize] != b'.' {
                    push_if_not_blocked(i - 1, j, Dir::Up);
                    push_if_not_blocked(i + 1, j, Dir::Down);
                    push_if_not_blocked(i, j - 1, Dir::Left);
                    push_if_not_blocked(i, j + 1, Dir::Right);
                }
            }
            _ => {}
        }
    }

    let mut cost = 0;
    let n = n as usize;
    let m = m as usize;
    println!("");
    for i in 0..n {
        for j in 0..m {
            print!("{}", grid[i][j] as char);
            // if input.as_bytes()[i * (n + 1) + j] == b'.' {
                cost += match grid[i][j] {
                    b'|' => 2,
                    b'-' => 3,
                    b'F' => 5,
                    b'7' => 7,
                    b'L' => 11,
                    b'J' => 13,
                    b'.' => 0,
                    b'#' => 0,
                    c => unreachable!("{} at {i} {j}", c as char),
                } * (1 + i + j * 1000);
            // }
        }
        println!();
    }

    cost as u64
}
