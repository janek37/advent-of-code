use std::io;

pub fn main() {
    let (seed, start, length) = parse_input();
    println!("{}", get_pass_password_word(&seed, start, length));
    println!("{}", get_pass_password_word(&seed, start + 100000000000000, length));
}

fn get_pass_password_word(seed: &str, start: usize, length: usize) -> String {
    (start..start + length).map(|n| get_nth_letter(seed, n-1)).collect()
}

fn get_nth_letter(seed: &str, n: usize) -> char {
    if n < seed.len() {
        seed.chars().nth(n).unwrap()
    } else {
        let step = ((2. * (n - seed.len()) as f32 + 0.25).sqrt() + 0.5).floor() as usize;
        let pos = n - seed.len() - step * (step - 1) / 2;
        get_nth_letter(seed, 2*step - pos - 2)
    }
}

fn parse_input() -> (String, usize, usize) {
    let lines: Vec<_> = io::stdin().lines().collect();
    let values: Vec<_> = lines.iter().map(
        |line| line.as_ref().unwrap().split_once(":").unwrap().1.trim().to_string()
    ).collect();
    (values[0].to_string(), values[1].parse().unwrap(), values[2].parse().unwrap())
}
