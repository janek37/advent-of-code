use std::collections::HashMap;
use std::io;
use std::io::Read;

pub fn main() {
    let program = parse_input();
    println!("{}", count_distance(&program));
    println!("{}", largest_distance(&program));
}

fn count_distance(program: &[i64]) -> i64 {
    6 - (-program[0]).rem_euclid(6) + program.windows(2).map(|pair| 6 - (pair[0] - pair[1]).rem_euclid(6)).sum::<i64>()
}

fn largest_distance(program: &[i64]) -> i64 {
    let last_color = program.iter().map(|&c| (-c).rem_euclid(6)).max().unwrap();
    program.len() as i64 * 6 - last_color
}

fn parse_input() -> Vec<i64> {
    let colors = HashMap::from([('r', 0), ('o', 1), ('y', 2), ('g', 3), ('b', 4), ('v', 5)]);
    io::stdin().bytes().filter_map(|c| colors.get(&(c.unwrap() as char))).copied().collect()
}
