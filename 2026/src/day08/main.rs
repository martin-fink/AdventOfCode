fn main() {
    println!(
        "part 1: {} {}",
        gen_pw_naive("abcde", 60, 8),
        gen_pw_naive("rvjqnghc", 1239, 16)
    );
    println!(
        "part 1: {} {}",
        gen_pw_efficient("abcde", 60, 8),
        gen_pw_efficient("rvjqnghc", 1239, 16)
    );
    println!(
        "part 2: {} {}",
        gen_pw_efficient("abcde", 100000000000000 + 60, 8),
        gen_pw_efficient("rvjqnghc", 100000000000000 + 1239, 16)
    );
}

fn gen_pw_naive(seed: &str, start: usize, len: usize) -> String {
    let seed = seed.as_bytes();
    let mut pw: Vec<u8> = Vec::new();
    for s in seed {
        pw.push(*s);
    }

    let mut step = 0;
    let mut gen_len = seed.len();
    while gen_len < start + len {
        for i in (0..=step).rev() {
            pw.push(pw[step + i]);
        }
        step += 1;
        gen_len += step;
    }

    String::from_utf8_lossy(&pw[start - 1..start - 1 + len]).to_string()
}

fn gen_pw_efficient(seed: &str, start: usize, len: usize) -> String {
    let mut s = String::with_capacity(len);

    for i in 0..len {
        s.push(get_pw_char_at(seed, start - 1 + i));
    }

    s
}

fn get_pw_char_at(seed: &str, index: usize) -> char {
    if index < seed.len() {
        return seed.as_bytes()[index] as char;
    }

    // otherwise we need to calculate in which step it is
    fn locate(start: usize, x: usize) -> (usize, usize) {
        if x < start {
            return (0, x);
        }
        let d = x - start;
        let k = ((8 * d + 1).isqrt() + 1) / 2;
        let offset = d - k * (k - 1) / 2;
        (k - 1, offset)
    }
    let (iteration, offset) = locate(seed.len(), index);
    get_pw_char_at(seed, iteration * 2 - (offset))
}

#[cfg(test)]
mod tests {
    use crate::get_pw_char_at;

    #[test]
    fn t() {
        // abcde
        //
        assert_eq!(get_pw_char_at("abcde", 0), 'a');
        assert_eq!(get_pw_char_at("abcde", 1), 'b');
        assert_eq!(get_pw_char_at("abcde", 2), 'c');
        assert_eq!(get_pw_char_at("abcde", 3), 'd');
        assert_eq!(get_pw_char_at("abcde", 4), 'e');
        assert_eq!(get_pw_char_at("abcde", 5), 'a');
        assert_eq!(get_pw_char_at("abcde", 6), 'c');
        assert_eq!(get_pw_char_at("abcde", 7), 'b');
        assert_eq!(get_pw_char_at("abcde", 8), 'e');
        assert_eq!(get_pw_char_at("abcde", 9), 'd');
        assert_eq!(get_pw_char_at("abcde", 10), 'c');
        assert_eq!(get_pw_char_at("abcde", 11), 'c');
    }
}
