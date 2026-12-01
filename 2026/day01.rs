use std::collections::HashMap;
use std::io;

pub fn main() {
    let ids = parse_input();
    let values_keys = sort_by_frequency(&ids);
    let length = values_keys.len();
    println!("{}", values_keys[length-1] * values_keys[length-2] * values_keys[length-3]);
    println!("{}", values_keys[0] * values_keys[1] * values_keys[2]);
}

fn sort_by_frequency(ids: &[u64]) -> Vec<u64> {
    let mut counts = HashMap::new();
    for &id in ids {
        *counts.entry(id).or_insert(0) += 1;
    }
    let mut entries: Vec<_> = counts.into_iter().collect();
    entries.sort_by_key(|&(count, id)| (id, count));
    entries.into_iter().map(|(id, _)| id).collect()
}

fn parse_input() -> Vec<u64> {
    io::stdin().lines().map(|line| line.unwrap().parse().unwrap()).collect()
}
