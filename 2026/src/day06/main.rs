use std::collections::{HashMap, HashSet};
use std::mem;
use std::str::FromStr;

fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    // println!("part 2: {} {}", part2(example), part2(input));
}

fn part1(input: &str) -> u32 {
    let mut edges: HashMap<u32, Vec<u32>> = HashMap::new();

    for l in input.lines() {
        let mut split = l.split("-");
        let from_node = u32::from_str(split.next().unwrap()).unwrap();
        let to_split = split.next().unwrap();
        let mut to = vec![];
        for to_node in to_split.split(",") {
            let to_node = u32::from_str(to_node).unwrap();
            to.push(to_node);
            edges.entry(to_node).or_default().push(from_node);
        }
        edges.entry(from_node).or_default().extend(&to);
    }

    let mut corners = [vec![], vec![], vec![], vec![]];
    let mut i = 0;
    for (from, to) in &edges {
        if to.len() == 2 {
            corners[i].push(*from);
            i += 1;
        }
    }

    // now run bfs four times
    let mut visited = [
        HashSet::new(),
        HashSet::new(),
        HashSet::new(),
        HashSet::new(),
    ];

    while !corners[0].is_empty() {
        let mut newly_added = [vec![], vec![], vec![], vec![]];
        for (i, worklist) in corners.iter_mut().enumerate() {
            for val in mem::take(worklist) {
                if !visited[i].insert(val) {
                    continue;
                }

                // otherwise push neighbours
                newly_added[i].extend(edges.get(&val).unwrap());
            }
        }

        // now we check if we have found the same item in all iterations
        for val in newly_added[0].iter() {
            if newly_added[1].contains(val)
                && newly_added[2].contains(val)
                && newly_added[3].contains(val)
            {
                return *val;
            }
        }
        corners = mem::take(&mut newly_added);
    }

    0
}
