use std::collections::HashSet;
use std::io;

pub fn main() {
    let buttons = parse_input();
    println!("{}", three_presses(&buttons).iter().sum::<u64>());
    println!("{}", all_results(&buttons).iter().sum::<u64>());
}

fn three_presses(buttons: &[Button]) -> HashSet<u64> {
    let zero_presses = HashSet::from([0]);
    let one_press = after_button(&zero_presses, buttons);
    let two_presses = after_button(&one_press, buttons);
    let three_presses = after_button(&two_presses, buttons);
    [zero_presses, one_press, two_presses, three_presses].into_iter().flatten().collect()
}

fn all_results(buttons: &[Button]) -> HashSet<u64> {
    let mut results = HashSet::from([0]);
    let mut last_length = 0;
    while results.len() > last_length {
        last_length = results.len();
        results = [after_button(&results, buttons), results].into_iter().flatten().collect();
    }
    results
}

fn after_button(nums: &HashSet<u64>, buttons: &[Button]) -> HashSet<u64> {
    nums.iter().flat_map(|&n| buttons.iter().map(move |&b| apply_button(n, b))).collect()
}

fn apply_button(n: u64, button: Button) -> u64 {
    let result = match button {
        Button::Append(k) => n * 10 + k, // assume single digit
        Button::Mult(k) => n * k,
        Button::Div(k) => n / k,
        Button::Replace(k, l) => replace_digit(n, k, l), // assume single digits
        Button::Oct => transform_oct(n)
    };
    if result < 10000 { result } else { n }
}

fn replace_digit(n: u64, k: u64, l: u64) -> u64 {
    if n == k {
        l
    } else if n < 10 {
        n
    } else if n % 10 == k {
        replace_digit(n / 10, k, l) * 10 + l
    } else {
        replace_digit(n / 10, k, l) * 10 + n % 10
    }
}

fn transform_oct(n: u64) -> u64 {
    if n == 0 {
        0
    } else {
        transform_oct(n / 8) * 10 + n % 8
    }
}

#[derive(Clone, Copy)]
enum Button {
    Append(u64),
    Mult(u64),
    Div(u64),
    Replace(u64, u64),
    Oct
}

fn parse_input() -> Vec<Button> {
    let mut buf = String::new();
    io::stdin().read_line(&mut buf).unwrap();
    buf.split_whitespace().map(parse_button).collect()
}

fn parse_button(b: &str) -> Button {
    if b.chars().nth(1).unwrap() == '*' {
        Button::Mult(b[2..b.len() - 1].parse().unwrap())
    } else if b.chars().nth(1).unwrap() == '/' {
        Button::Div(b[2..b.len() - 1].parse().unwrap())
    } else if b.chars().nth(2).unwrap() == '-' {
        Button::Replace(b[1..2].parse().unwrap(), b[4..5].parse().unwrap())
    } else if b.chars().nth(1).unwrap() == 'o' {
        Button::Oct
    } else if b.chars().nth(1).unwrap() == 'b' {
        Button::Div(10)
    } else {
        Button::Append(b[1..b.len() - 1].parse().unwrap())
    }
}
