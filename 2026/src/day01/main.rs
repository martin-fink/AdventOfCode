use std::collections::HashMap;

fn main() {
    println!("part 1");
    println!("{}", most_common(include_str!("./example.txt")));
    println!("{}", most_common(include_str!("./input.txt")));
    println!("part 2");
    println!("{}", least_common(include_str!("./example.txt")));
    println!("{}", least_common(include_str!("./input.txt")));
}

fn most_common(s: &str) -> u32 {
    let mut map = HashMap::<u32, u32>::new();
    for line in s.lines().map(str::parse::<u32>).map(Result::unwrap) {
        *map.entry(line).or_default() += 1;
    }

    let mut vec = map.into_iter().map(|(k, v)| (v, k)).collect::<Vec<_>>();
    vec.sort();

    vec.iter().rev().take(3).fold(1, |acc, v| acc * v.1)
}
fn least_common(s: &str) -> u32 {
    let mut map = HashMap::<u32, u32>::new();
    for line in s.lines().map(str::parse::<u32>).map(Result::unwrap) {
        *map.entry(line).or_default() += 1;
    }

    let mut vec = map.into_iter().map(|(k, v)| (v, k)).collect::<Vec<_>>();
    vec.sort();

    vec.iter().take(3).fold(1, |acc, v| acc * v.1)
}
