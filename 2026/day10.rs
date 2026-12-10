use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap, VecDeque};
use std::io;
use crate::day10::Tile::{Crystal, Shelter};

pub fn main() {
    let regions = parse_input();
    println!("{}", regions.iter().map(|(region, robots)| solve_region(region, robots)).product::<usize>());
    println!("{}", regions.iter().map(|(region, robots)| solve_broadcast(region, robots)).product::<usize>());
}

fn solve_region(region: &[Vec<Tile>], robots: &[(usize, usize)]) -> usize {
    let distances = get_distances(region);
    robots.iter().map(|&robot| distances[robot.1][robot.0]).sum()
}

fn solve_broadcast(region: &[Vec<Tile>], robots: &[(usize, usize)]) -> usize {
    let distances = get_distances(region);
    let mut best_distances_from_start = HashMap::from([(robots.to_vec(), 0)]);
    let h_start = robots.iter().map(|&pos| distances[pos.1][pos.0]).max().unwrap();
    let mut heap = BinaryHeap::from([Reverse((h_start, robots.to_vec()))]);
    loop {
        let Reverse((_, positions)) = heap.pop().unwrap();
        let distance = best_distances_from_start[&positions];
        if positions.iter().all(|pos| region[pos.1][pos.0] == Shelter) {
            return distance;
        }
        let neighbors = get_multi_neighbors(region, &positions);
        neighbors.iter().for_each(
            |neighbor| {
                if distance + 1 < best_distances_from_start.get(neighbor).cloned().unwrap_or(usize::MAX) {
                    best_distances_from_start.entry(neighbor.to_owned()).insert_entry(distance + 1);
                    let h = neighbor.iter().map(|&pos| distances[pos.1][pos.0]).max().unwrap();
                    heap.push(Reverse((distance + 1 + h, neighbor.to_owned())));
                }
            }
        );
    }
}

fn get_distances(region: &[Vec<Tile>]) -> Vec<Vec<usize>> {
    let mut distances: Vec<Vec<usize>> = Vec::from_fn(region.len(), |y| vec![usize::MAX; region[y].len()]);
    let mut stack: VecDeque<((usize, usize), usize)> = get_shelters(region).iter().map(|&shelter| (shelter, 0)).collect();
    while let Some((position, distance)) = stack.pop_front() {
        if distances[position.1][position.0] != usize::MAX {
            continue;
        }
        distances[position.1][position.0] = distance;
        let neighbors = get_neighbors(region, position);
        neighbors.iter().for_each(|&neighbor| stack.push_back((neighbor, distance + 1)));
    };
    distances
}

fn get_shelters(region: &[Vec<Tile>]) -> Vec<(usize, usize)> {
    region.iter().enumerate().flat_map(
        |(y, row)| row.iter().enumerate().filter_map(
            move |(x, &tile)| (tile == Shelter).then_some((x, y))
        )
    ).collect()
}

fn get_neighbors(region: &[Vec<Tile>], xy: (usize, usize)) -> Vec<(usize, usize)> {
    DIRECTIONS.iter().filter_map(|&dir| get_neighbor(region, xy, dir)).collect()
}

fn get_multi_neighbors(region: &[Vec<Tile>], positions: &[(usize, usize)]) -> Vec<Vec<(usize, usize)>> {
    DIRECTIONS.iter().map(
        |&dir| positions.iter().map(|&pos| get_neighbor(region, pos, dir).unwrap_or(pos)).collect()
    ).collect()
}

fn get_neighbor(region: &[Vec<Tile>], position: (usize, usize), direction: (isize, isize)) -> Option<(usize, usize)> {
    let newx = (position.0 as isize + direction.0) as usize;
    let newy = (position.1 as isize + direction.1) as usize;
    (region[newy][newx] != Crystal).then_some((newx, newy))
}

const DIRECTIONS: [(isize, isize); 4] = [(0, 1), (1, 0), (0, -1), (-1, 0)];

#[derive(Eq, PartialEq, Copy, Clone, Debug)]
enum Tile {
    Path,
    Shelter,
    Crystal,
}

type Region = (Vec<Vec<Tile>>, Vec<(usize, usize)>);

fn parse_input() -> Vec<Region> {
    let mut regions = Vec::new();
    let mut region = Vec::new();
    let mut robots = Vec::new();
    let mut y = 0;
    for line in io::stdin().lines() {
        let line = line.unwrap();
        let trimmed = line.trim();
        if trimmed.is_empty() {
            regions.push((region, robots));
            region = Vec::new();
            robots = Vec::new();
            y = 0;
        } else {
            let row = trimmed.chars().map(parse_tile).collect();
            region.push(row);
            if robots.is_empty() {
                robots = trimmed.chars().enumerate().filter_map(
                    |(x, c)| (c == '@').then_some((x, y))
                ).collect(); // all robots are always in one row
            }
            y += 1;
        }
    }
    regions.push((region, robots));
    regions
}

fn parse_tile(c: char) -> Tile {
    match c {
        '#' => Tile::Crystal,
        'S' => Tile::Shelter,
        _ => Tile::Path,
    }
}
