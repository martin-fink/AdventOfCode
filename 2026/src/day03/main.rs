fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    println!("part 2: {} {}", part2(example), part2(input));
}

fn part1(input: &str) -> u32 {
    let grid = input.lines().map(str::as_bytes).collect::<Vec<_>>();

    let n = grid.len();
    let m = grid[0].len();

    let mut squares = 0;

    for i in 0..n {
        for j in 0..m {
            for d in 1..usize::min(n - i, m - j) {
                if grid[i][j] == b'#'
                    && grid[i + d][j] == b'#'
                    && grid[i][j + d] == b'#'
                    && grid[i + d][j + d] == b'#'
                {
                    squares += 1;
                }
            }
        }
    }

    squares
}

fn part2(input: &str) -> u32 {
    let grid = input.lines().map(str::as_bytes).collect::<Vec<_>>();

    let n = grid.len();
    let m = grid[0].len();

    let mut squares = 0;

    for i in 0..n {
        for j in 0..m {
            for d in 1..usize::min(n - i, m - j) {
                for rot in 0..d {
                    if grid[i][j + rot] == b'#'
                        && grid[i + d - rot][j] == b'#'
                        && grid[i + rot][j + d] == b'#'
                        && grid[i + d][j + d - rot] == b'#'
                    {
                        squares += 1;
                    }
                }
            }
        }
    }

    squares
}
