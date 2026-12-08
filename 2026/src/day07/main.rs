use std::collections::hash_map::Entry;
use std::collections::HashMap;
use std::str::FromStr;
use z3::ast::{Bool, Int, Real};
use z3::{SatResult, Solver, Tactic};

fn main() {
    let example = include_str!("./example.txt").trim();
    let input = include_str!("./input.txt").trim();
    println!("part 1: {} {}", find(example, "SHOVEL"), find(input, "SHOVEL"));
    println!("part 2: {}", find(input, "X"));
}

#[derive(Clone)]
enum Loc {
    At(i32, i32),
    From(i32, i32, String),
    Between(String, String),
}

fn parse_inputs(input: &str) -> Vec<(String, Loc)> {
    let mut locations = Vec::new();

    for l in input.lines() {
        let mut iter = l.split_whitespace().peekable();
        let name = iter.next().unwrap().to_string();

        // 'is'
        iter.next();
        let loc = if iter.peek() == Some(&"at") {
            // 'at'
            iter.next();
            let l = iter.next().unwrap();
            let mut l = l.split(",").peekable();
            Loc::At(i32::from_str(l.next().unwrap()).unwrap(), i32::from_str(l.next().unwrap()).unwrap())
        } else if iter.peek() == Some(&"between") {
            // 'between'
            iter.next();
            let a = iter.next().unwrap().to_string();
            iter.next();
            let b = iter.next().unwrap().to_string();
            Loc::Between(a, b)
        } else {
            let l = iter.next().unwrap();
            let mut l = l.split(",");
            let next_pos = |l: Option<&str>| {
                let s = l.unwrap();
                let d = i32::from_str(&s[1..]).unwrap();
                if s.as_bytes()[0] == b'+' {
                    d
                } else {
                    -d
                }
            };
            let x = next_pos(l.next());
            let y = next_pos(l.next());

            // 'from'
            iter.next();
            let name2 = iter.next().unwrap().to_string();

            Loc::From(x, y, name2)
        };

        locations.push((name, loc));
    }

    locations
}


// fn find(loc: &mut HashMap<String, Loc>, name: &str) -> (i32, i32) {
//     let Some(inst) = loc.get(name) else {
//         panic!("{name}");
//     };
//
//     let (x, y) = match inst.clone() {
//         Loc::From(x, y, name) => {
//             let (x2, y2) = find(loc, &name);
//             (x2 + x, y2 + y)
//         }
//         Loc::Between(a, b) => {
//             let (x1, y1) = find(loc, &a);
//             let (x2, y2) = find(loc, &b);
//
//             let xsmall = x1.min(x2);
//             let xbig = x1.max(x2);
//             let ysmall = y1.min(y2);
//             let ybig = y1.max(y2);
//
//             (xsmall + (xbig - xsmall) / 2, ysmall + (ybig - ysmall) / 2)
//         }
//         Loc::At(x, y) => return (x, y),
//     };
//
//     loc.insert(name.to_string(), Loc::At(x, y));
//
//     (x, y)
// }

fn find(input: &str, loc: &str) -> String {
    let map = parse_inputs(input);
    let solver = Solver::new();

    let mut vars: HashMap<String, (Real, Real)> = HashMap::new();
    let mut get_or_create_var = |name: String| {
        match vars.entry(name) {
            Entry::Occupied(e) => {e.get().clone()}
            Entry::Vacant(v) => {
                let k_x = Real::fresh_const(&format!("{}_x", v.key()));
                let k_y = Real::fresh_const(&format!("{}_y", v.key()));

                v.insert((k_x.clone(), k_y.clone())).clone()
            }
        }
    };

    for (k, v) in map.into_iter() {
        let (k_x, k_y) = get_or_create_var(k);
        match v {
            Loc::At(x, y) => {
                solver.assert(&k_x.eq(Real::from_rational(x as i64, 1)));
                solver.assert(&k_y.eq(Real::from_rational(y as i64, 1)));
            }
            Loc::From(x, y, from) => {
                let (from_x, from_y) = get_or_create_var(from);
                solver.assert(&k_x.eq(from_x + Real::from_rational(x as i64, 1)));
                solver.assert(&k_y.eq(from_y + Real::from_rational(y as i64, 1)));
            }
            Loc::Between(a, b) => {
                let (a_x, a_y) = get_or_create_var(a);
                let (b_x, b_y) = get_or_create_var(b);
                solver.assert(&(k_x * Real::from_rational(2, 1)).eq(a_x + b_x));
                solver.assert(&(k_y * Real::from_rational(2, 1)).eq(a_y + b_y));
            }
        }
    }

    let (x, y) = get_or_create_var(loc.to_string());
    for solution in solver.solutions([x, y], false) {
        return format!("{},{}", solution[0].approx_f64() as i64, solution[1].approx_f64() as i64);
    }
    panic!("no solution found");
}
