use std::collections::HashSet;
use std::str::FromStr;

fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", part1(example), part1(input));
    println!("part 2: {} {}", part2(example), part2(input));
}

fn part1(input: &str) -> u32 {
    let buttons = input.split(" ").collect::<Vec<_>>();
    let mut acc = vec![];
    let mut result = 0;
    possible_presses(&buttons, &mut acc, &mut Default::default(), &mut result);
    result
}

fn possible_presses<'a, 'b>(
    buttons: &'b [&'a str],
    acc: &'b mut Vec<&'a str>,
    seen: &mut HashSet<u32>,
    result: &'b mut u32,
) {
    if acc.len() > 3 {
        return;
    }

    let new = run("0", &acc);
    if seen.insert(new) {
        *result += new;
    }
    for &button in buttons {
        acc.push(button);
        possible_presses(buttons, acc, seen, result);
        acc.pop();
    }
}

fn press_button(acc: &mut String, button: &str) {
    if button == "[oct]" {
        let val = u64::from_str(&acc).unwrap();
        *acc = format!("{:o}", val);
    } else if button == "[bksp]" {
        acc.pop();
        if acc.is_empty() {
            acc.push('0');
        }
    } else if button.contains("/") {
        let val = u64::from_str(&acc).unwrap();
        let div = u64::from_str(&button[2..button.len() - 1]).unwrap();
        *acc = format!("{}", val / div);
    } else if button.contains("*") {
        let val = u64::from_str(&acc).unwrap();
        let mul = u64::from_str(&button[2..button.len() - 1]).unwrap();
        *acc = format!("{}", val * mul);
    } else if button.contains("->") {
        let from = &button[1..2];
        let to = &button[4..5];
        *acc = acc.replace(from, to);
    } else {
        if acc == "0" {
            acc.pop();
        }
        acc.push_str(&button[1..button.len() - 1]);
    }
}

fn run(start: &str, buttons: &[&str]) -> u32 {
    let mut acc = start.to_string();
    for b in buttons {
        press_button(&mut acc, b);
    }
    u32::from_str(&acc).unwrap()
}

fn part2(input: &str) -> u32 {
    let buttons = input.split(" ").collect::<Vec<_>>();
    let mut result = 0;
    possible_presses_2(
        &buttons,
        "0".to_string(),
        &mut Default::default(),
        &mut result,
    );
    result
}

fn possible_presses_2<'a, 'b>(
    buttons: &'b [&'a str],
    mut acc: String,
    seen: &mut HashSet<String>,
    result: &'b mut u32,
) {
    if acc.len() > 4 || !seen.insert(acc.clone()) {
        return;
    }

    *result += u32::from_str(&acc).unwrap();
    for &button in buttons {
        let old = acc;
        let mut new = old.clone();
        press_button(&mut new, button);
        possible_presses_2(buttons, new, seen, result);
        acc = old;
    }
}
