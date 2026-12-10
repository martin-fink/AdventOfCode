use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashSet, VecDeque};

fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    println!("part 2: {}", part2(example));
    println!("part 2: {}", part2(input));
}

fn part1(input: &str) -> u64 {
    input
        .split("\n\n")
        .map(str::trim)
        .map(steps_for_region)
        .fold(1, |acc, e| acc * e)
}

fn steps_for_region(input: &str) -> u64 {
    let grid = input
        .lines()
        .map(|s| s.as_bytes().to_vec())
        .collect::<Vec<_>>();

    let n = grid.len();
    let m = grid[0].len();

    let mut steps = 0;

    let mut robots = vec![];
    for i in 0..n {
        for j in 0..m {
            if grid[i][j] == b'@' {
                robots.push((i, j));
            }
        }
    }

    // since all robots are isolated, we can reuse a seen map for all
    let mut seen = vec![vec![false; m]; n];

    for (i, j) in robots {
        let mut queue = VecDeque::new();
        queue.push_back((i, j, 0));
        while let Some((i, j, s)) = queue.pop_front() {
            if grid[i][j] == b'S' {
                steps += s;
                break;
            }
            if seen[i][j] || grid[i][j] == b'#' {
                continue;
            }
            seen[i][j] = true;
            queue.push_back((i - 1, j, s + 1));
            queue.push_back((i + 1, j, s + 1));
            queue.push_back((i, j - 1, s + 1));
            queue.push_back((i, j + 1, s + 1));
        }
    }

    steps
}

fn part2(input: &str) -> u64 {
    input
        .split("\n\n")
        .map(str::trim)
        .map(broadcast_steps_for_region)
        .fold(1, |acc, e| acc * e)
}

fn broadcast_steps_for_region(input: &str) -> u64 {
    let grid = input
        .lines()
        .map(|s| s.as_bytes().to_vec())
        .collect::<Vec<_>>();

    let n = grid.len();
    let m = grid[0].len();

    let mut robots = vec![];
    let mut goals = vec![];
    for i in 0..n {
        for j in 0..m {
            if grid[i][j] == b'@' {
                robots.push((i, j));
            }
            if grid[i][j] == b'S' {
                goals.push((i, j));
            }
        }
    }

    let mut seen = HashSet::new();
    let dist = precompute_min_dist_to_goal(&grid, &goals);

    let mut queue = BinaryHeap::new();
    queue.push((Reverse(0), 0, robots));
    while let Some((Reverse(_), steps, robots)) = queue.pop() {
        if robots.iter().copied().all(|(i, j)| grid[i][j] == b'S') {
            return steps;
        }
        if !seen.insert(robots.clone()) {
            continue;
        }

        for (i_d, j_d) in [(1, 0), (-1, 0), (0, 1), (0, -1)] {
            let new_robots = robots
                .iter()
                .copied()
                .map(|(i, j)| {
                    let new_i = (i as isize + i_d) as usize;
                    let new_j = (j as isize + j_d) as usize;
                    if grid[new_i][new_j] == b'#' { (i, j) } else { (new_i, new_j) }
                })
                .collect::<Vec<_>>();
            queue.push((
                Reverse(steps + new_robots.iter().map(|(i, j)| dist[*i][*j]).max().unwrap()),
                steps + 1,
                new_robots,
            ))
        }
    }

    panic!("nothing found")
}

fn precompute_min_dist_to_goal(grid: &Vec<Vec<u8>>, goals: &[(usize, usize)]) -> Vec<Vec<u64>> {
    let n = grid.len();
    let m = grid[0].len();

    let mut result = vec![vec![u64::MAX; m]; n];

    let mut queue = VecDeque::new();
    for &(i, j) in goals {
        queue.push_back((i, j, 0));
    }
    while let Some((i, j, dist)) = queue.pop_front() {
        if result[i][j] <= dist {
            continue;
        }
        if grid[i][j] == b'#' {
            continue;
        }
        result[i][j] = dist;

        queue.push_back((i - 1, j, dist + 1));
        queue.push_back((i + 1, j, dist + 1));
        queue.push_back((i, j - 1, dist + 1));
        queue.push_back((i, j + 1, dist + 1));
    }

    result
}

