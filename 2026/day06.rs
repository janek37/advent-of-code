use std::collections::{HashMap, HashSet};
use std::io;

pub fn main() {
    let connections = parse_input();
    let neighbors = get_neighbors(&connections);
    let grid = get_grid(&neighbors);
    println!("{}", find_middle_id(&grid));
    let (x, y) = find_target_coordinates(&grid, 2026);
    print!("{},{}", x, y);
}

fn find_middle_id(grid: &[Vec<u64>]) -> u64 {
    let middle_line = &grid[grid.len() / 2];
    middle_line[middle_line.len() / 2]
}

fn find_target_coordinates(grid: &[Vec<u64>], id: u64) -> (isize, isize) {
    let coord1 = find_coordinates(grid, 1);
    let coord2 = find_coordinates(grid, 2);
    // let coord3 = find_coordinates(&grid, 3);
    let coord = find_coordinates(grid, id);
    if coord1.0.abs_diff(coord2.0) == 29 {
        let x = find_target_coordinate(coord1.1, coord2.1, coord.1, 47, 29);
        let y = find_target_coordinate(coord1.0, coord2.0, coord.0, 30, 59);
        (x, y)
    } else {
        let x = find_target_coordinate(coord1.0, coord2.0, coord.0, 47, 29);
        let y = find_target_coordinate(coord1.1, coord2.1, coord.1, 30, 59);
        (x, y)
    }
}

fn find_target_coordinate(coord1: isize, coord2: isize, coord: isize, target1: isize, target2: isize) -> isize {
    target1 + if (coord1 < coord2) == (target1 < target2) {
        coord - coord1
    } else {
        -coord + coord1
    }
}

fn find_coordinates(grid: &[Vec<u64>], id: u64) -> (isize, isize) {
    grid.iter().enumerate().find_map(
        |(y, row)| row.iter().enumerate().find_map(
            |(x, &id2)| if id2 == id { Some(x) } else { None }
        ).map(|x| (x as isize, y as isize))
    ).unwrap()
}

fn get_grid(neighbors: &HashMap<u64, Vec<u64>>) -> Vec<Vec<u64>> {
    let corner = neighbors.iter().find_map(|(a, ids)| if ids.len() == 2 { Some(*a) } else { None }).unwrap();
    let mut line = find_edge(neighbors, corner, 0);
    let mut grid = vec![line.clone()];
    let mut seen: HashSet<u64> = line.iter().cloned().collect();
    while grid.len() == 1 || neighbor_count(neighbors, line[0]) == 3 {
        line = find_next_line(neighbors, &line, &seen);
        seen.extend(line.clone());
        grid.push(line.clone());
    }
    grid
}

fn find_next_line(neighbors: &HashMap<u64, Vec<u64>>, line: &[u64], seen: &HashSet<u64>) -> Vec<u64> {
    line.iter().map(|id| neighbors[id].iter().cloned().find(|id2| !seen.contains(id2)).unwrap()).collect()
}

fn find_edge(neighbors: &HashMap<u64, Vec<u64>>, corner: u64, idx: usize) -> Vec<u64> {
    let corner_neighbors = &neighbors[&corner];
    let mut edge_1 = vec![corner, corner_neighbors[idx]];
    while edge_1.len() == 1 || neighbor_count(neighbors, edge_1.last().copied().unwrap()) == 3 {
        let second_last_light = edge_1.get(edge_1.len() - 2).unwrap();
        let last_light = edge_1.last().unwrap();
        let next_light = neighbors[last_light].iter().find(
            |&&b| b != *second_last_light && neighbor_count(neighbors, b) < 4
        ).unwrap();
        edge_1.push(*next_light);
    };
    edge_1
}

fn get_neighbors(connections: &[(u64, u64)]) -> HashMap<u64, Vec<u64>> {
    let mut neighbors = HashMap::new();
    for &(a, b) in connections {
        neighbors.entry(a).or_insert_with(Vec::new).push(b);
        neighbors.entry(b).or_insert_with(Vec::new).push(a);
    };
    neighbors
}

fn neighbor_count(neighbors: &HashMap<u64, Vec<u64>>, id: u64) -> usize {
    neighbors[&id].len()
}

fn parse_input() -> Vec<(u64, u64)> {
    io::stdin().lines().flat_map(|l| parse_line(l.unwrap())).collect()
}

fn parse_line(line: String) -> Vec<(u64, u64)> {
    let (id, ids) = line.split_once("-").unwrap();
    ids.split(",").map(|id2| (id.parse().unwrap(), id2.parse().unwrap())).collect()
}
