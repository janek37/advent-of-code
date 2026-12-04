use std::io;

pub fn main() {
    let forest = parse_input();
    println!("{}", count_straight_squares(&forest));
    println!("{}", count_all_squares(&forest));
}

fn count_straight_squares(forest: &[(i64, i64)]) -> u64 {
    forest.iter().map(|&(x, y)| { count_straight_squares_at(forest, x, y) }).sum()
}

fn count_straight_squares_at(forest: &[(i64, i64)], x: i64, y: i64) -> u64 {
    forest.iter().map(|&(x2, y2)| if y2 == y && x2 > x { check_square(forest, x, y, x2, y) as u64 } else { 0 }).sum()
}

fn count_all_squares(forest: &[(i64, i64)]) -> u64 {
    forest.iter().map(|&(x, y)| { count_all_squares_at(forest, x, y) }).sum()
}

fn count_all_squares_at(forest: &[(i64, i64)], x: i64, y: i64) -> u64 {
    forest.iter().map(
        |&(x2, y2)|
            if y2 >= y && x2 > x {
                check_square(forest, x, y, x2, y2) as u64
            } else { 0 }
    ).sum()
}

fn check_square(forest: &[(i64, i64)], x1: i64, y1: i64, x2: i64, y2: i64) -> bool {
    let (dx, dy) = (x2 - x1, y2 - y1);
    let p3 = (x1 + dy, y1 - dx);
    let p4 = (x2 + dy, y2 - dx);
    forest.contains(&p3) && forest.contains(&p4)
}

fn parse_input() -> Vec<(i64, i64)> {
    io::stdin().lines().enumerate().flat_map(|(y, line)| parse_line(&line.unwrap(), y as i64)).collect()
}

fn parse_line(line: &str, y: i64) -> Vec<(i64, i64)> {
    line.chars().enumerate().filter_map(|(x, c)| if c == '#' { Some((x as i64, y)) } else { None }).collect()
}
