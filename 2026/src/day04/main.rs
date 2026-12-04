fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    println!("part 2: {} {}", part2(example), part2(input));
}

fn part1(input: &str) -> u32 {
    let mut insts = 0;

    for line in input.lines() {
        for i in (1..=line.len()) {
            let bytes = vec![b'?'; i];
            if insts_match(line, bytes) {
                insts += i as u32;
                break;
            }
        }
    }

    insts
}

fn part2(input: &str) -> u32 {
    let input = input.replace("\n", "");
    for i in (1..=input.len()) {
        let bytes = vec![b'?'; i];
        if insts_match(&input, bytes) {
            return i as u32;
        }
    }

    unreachable!()
}

fn insts_match(barcode: &str, mut insts: Vec<u8>) -> bool {
    let barcode = barcode.as_bytes();
    // all ascii, so it is safe

    let n = insts.len();
    for (i, b) in insts.iter_mut().enumerate() {
        let mut j = i;
        while j < barcode.len() {
            if *b == barcode[j] || barcode[j] == b'?' {
                j += n;
            } else if *b == b'?' {
                *b = barcode[j]; // need to lock in now
                j += n;
            } else {
                return false;
            }
        }
    }

    true
}
