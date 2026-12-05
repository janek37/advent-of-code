use std::collections::HashSet;
use std::io;

pub fn main() {
    let barcodes: Vec<_> = io::stdin().lines().map(|l| l.unwrap().trim().to_string()).collect();
    println!("{}", barcodes.iter().map(|s| find_min_length(s)).sum::<usize>());
    let barcode = barcodes.join("");
    println!("{}", find_min_length(&barcode));
}

fn find_min_length(barcode: &str) -> usize {
    (1..barcode.len()+1).find(|&n| check_length(barcode, n)).unwrap()
}

fn check_length(barcode: &str, n: usize) -> bool {
    (0..n).all(|i| barcode.chars().skip(i).step_by(n).filter(|&ch| ch != '?').collect::<HashSet<_>>().len() <= 1)
}
