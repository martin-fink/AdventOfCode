fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    println!("part 2: {} {}", part2(example), part2(input));
}

fn color_index(c: u8) -> usize {
    match c {
        b'r' => 0,
        b'o' => 1,
        b'y' => 2,
        b'g' => 3,
        b'b' => 4,
        b'v' => 5,
        _ => unreachable!("unexpected color {:?}", c as char),
    }
}

fn step(from: usize, to: usize) -> u32 {
    ((to + 5 - from) % 6 + 1) as u32
}

fn part1(input: &str) -> u32 {
    let mut pos = 0;
    let mut dist = 0;
    for b in input.trim().bytes() {
        let next = color_index(b);
        dist += step(pos, next);
        pos = next;
    }
    dist
}

fn count_colors(input: &str) -> [u32; 6] {
    let mut counts = [0; 6];
    for b in input.trim().bytes() {
        counts[color_index(b)] += 1;
    }
    counts
}

fn part2(input: &str) -> u32 {
    let mut counts = count_colors(input);
    let mut pos = 0;
    let mut dist = 0;
    while let Some(next) = (0..6)
        .map(|back| (pos + 6 - back) % 6)
        .find(|&i| counts[i] > 0)
    {
        counts[next] -= 1;
        dist += step(pos, next);
        pos = next;
    }
    dist
}