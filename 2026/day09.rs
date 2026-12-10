use std::io;
use crate::day09::Direction::{Down, Left, Right, Up};
use crate::day09::Tile::{Damaged, DownLeft, DownRight, LeftRight, Obstruction, UpDown, UpLeft, UpRight};

pub fn main() {
    let grid = parse_input();
    println!("{}", compute_print_time(&deduce(&grid, true)));
    println!("{}", compute_print_time(&deduce(&grid, false)));
}

fn compute_print_time(grid: &[Vec<Tile>]) -> usize {
    grid.iter().enumerate().map(
        |(y, row)| row.iter().enumerate().map(|(x, &tile)| tile_print_time(tile, (x, y))).sum::<usize>()
    ).sum()
}

fn tile_print_time(tile: Tile, xy: (usize, usize)) -> usize {
    tile.base_print_time() * (1 + xy.1 + xy.0 * 1000)
}

fn deduce(grid: &[Vec<Tile>], partial: bool) -> Vec<Vec<Tile>> {
    let mut current_grid = grid.to_vec();
    loop {
        let (new_grid, changed) = deduce_step(&current_grid, !partial);
        if !changed {
            break;
        }
        current_grid = new_grid;
    };
    current_grid
}

fn deduce_step(grid: &[Vec<Tile>], avoid_loop: bool) -> (Vec<Vec<Tile>>, bool) {
    let mut changed = false;
    let mut new_grid = Vec::new();
    for (y, row) in grid.iter().enumerate() {
        let mut new_row = Vec::new();
        for (x, &tile) in row.iter().enumerate() {
            let new_tile = deduce_tile(grid, (x, y), avoid_loop);
            if tile != new_tile {
                changed = true;
            }
            new_row.push(new_tile);
        }
        new_grid.push(new_row);
    };
    (new_grid, changed)
}

fn deduce_tile(grid: &[Vec<Tile>], xy: (usize, usize), avoid_loop: bool) -> Tile {
    let possible_tiles = find_possible_tiles(grid, xy, avoid_loop);
    if possible_tiles.len() == 1 {
        possible_tiles[0]
    } else {
        Damaged
    }
}

fn find_possible_tiles(grid: &[Vec<Tile>], xy: (usize, usize), avoid_loop: bool) -> Vec<Tile> {
    if grid[xy.1][xy.0] != Damaged {
        return vec![grid[xy.1][xy.0]];
    }
    let neighbors = get_neighbors(grid, xy);
    let open_dirs: Vec<_> = neighbors.iter().filter_map(
        |&(coord, dir)| if grid[coord.1][coord.0].is_open(dir.reverse()) { Some(dir) } else { None }
    ).collect();
    let forced_dirs: Vec<_> = neighbors.iter().filter_map(
        |&(coord, dir)| if grid[coord.1][coord.0].is_forced(dir.reverse()) { Some(dir) } else { None }
    ).collect();

    let possible_tiles = if forced_dirs.len() == 2 {
        vec![Tile::from_dirs(forced_dirs[0], forced_dirs[1])]
    } else if forced_dirs.len() == 1 {
        let forced_dir = forced_dirs[0];
        open_dirs.into_iter().filter_map(|dir| if dir == forced_dir { None } else { Some(Tile::from_dirs(forced_dir, dir)) }).collect()
    } else {
        open_dirs.iter().flat_map(
            |&dir|
            open_dirs.iter().filter_map(
                |&other_dir| if dir < other_dir { Some(Tile::from_dirs(dir, other_dir)) } else { None }
            ).collect::<Vec<_>>()
        ).collect()
    };
    if avoid_loop {
        possible_tiles.into_iter().filter(|&tile| !forces_immediate_loop(grid, xy, tile)).collect()
    }
    else {
        possible_tiles
    }
}

fn forces_immediate_loop(grid: &[Vec<Tile>], xy: (usize, usize), tile: Tile) -> bool {
    let neighbors = get_neighbors(grid, xy);
    let connected_neighbord: Vec<_> = neighbors.into_iter().filter(
        |&(_, dir)| tile.is_open(dir)
    ).collect();
    let damaged_neighbors: Vec<_> = connected_neighbord.iter().filter(|&(coord, _)| grid[coord.1][coord.0] == Damaged).collect();
    let trace: Vec<_> = connected_neighbord.iter().filter(|&(coord, _)| grid[coord.1][coord.0] != Damaged).collect();
    if trace.len() != 1 { return false; }
    let mut current_trace = *trace[0];
    while let Some(next_trace) = find_next_trace(grid, current_trace.0, current_trace.1) {
        current_trace = next_trace;
    };
    current_trace.0 == damaged_neighbors[0].0
}

fn find_next_trace(grid: &[Vec<Tile>], xy: (usize, usize), dir: Direction) -> Option<((usize, usize), Direction)> {
    let neighbors = get_neighbors(grid, xy);
    let tile = grid[xy.1][xy.0];
    if tile == Damaged {
        return None;
    }
    let next_traces: Vec<_> = neighbors.into_iter().filter(
        |&(_coord, new_dir)| tile.is_open(new_dir) && new_dir != dir.reverse()
    ).collect();
    Some(next_traces[0])
}

fn get_neighbors(grid: &[Vec<Tile>], xy: (usize, usize)) -> Vec<((usize, usize), Direction)> {
    DIRECTIONS.iter().filter_map(|&dir| get_neighbor(grid, xy, dir).map(|coord| (coord, dir))).collect()
}

fn get_neighbor(grid: &[Vec<Tile>], xy: (usize, usize), dir: Direction) -> Option<(usize, usize)> {
    let (dx, dy) = dir.delta();
    let nx = xy.0 as isize + dx;
    let ny = xy.1 as isize + dy;
    if nx >= 0 && ny >= 0 && nx < grid[0].len() as isize && ny < grid.len() as isize {
        Some((nx as usize, ny as usize))
    } else {
        None
    }
}

#[derive(Eq, PartialEq, Clone, PartialOrd, Copy, Ord, Debug)]
enum Direction {
    Up,
    Down,
    Left,
    Right,
}

impl Direction {
    fn delta(&self) -> (isize, isize) {
        match self {
            Up => (0, -1),
            Down => (0, 1),
            Left => (-1, 0),
            Right => (1, 0),
        }
    }

    fn reverse(&self) -> Direction {
        match self {
            Up => Down,
            Down => Up,
            Left => Right,
            Right => Left,
        }
    }
}

const DIRECTIONS: [Direction;4] = [Up, Down, Left, Right];

#[derive(Eq, PartialEq, Clone, Copy)]
enum Tile {
    Damaged,
    UpDown,
    LeftRight,
    UpLeft,
    UpRight,
    DownLeft,
    DownRight,
    Obstruction,
}

impl Tile {
    fn is_open(&self, dir: Direction) -> bool {
        match self {
            Damaged => true,
            UpDown => dir == Up || dir == Down,
            LeftRight => dir == Left || dir == Right,
            UpLeft => dir == Up || dir == Left,
            UpRight => dir == Up || dir == Right,
            DownLeft => dir == Left || dir == Down,
            DownRight => dir == Down || dir == Right,
            Obstruction => false,
        }
    }

    fn is_forced(&self, dir: Direction) -> bool {
        self.is_open(dir) && self != &Damaged
    }

    fn base_print_time(&self) -> usize {
        match self {
            Damaged => 0,
            Obstruction => 0,
            UpDown => 2,
            LeftRight => 3,
            DownRight => 5,
            DownLeft => 7,
            UpRight => 11,
            UpLeft => 13,
        }
    }

    fn from_dirs(dir1: Direction, dir2: Direction) -> Tile {
        assert_ne!(dir1, dir2);
        if dir1 == Up || dir2 == Up {
            if dir1 == Down || dir2 == Down {
                UpDown
            } else if dir1 == Left || dir2 == Left {
                UpLeft
            } else {
                UpRight
            }
        } else if dir1 == Down || dir2 == Down {
            if dir1 == Left || dir2 == Left {
                DownLeft
            } else  {
                DownRight
            }
        } else  {
            LeftRight
        }
    }
}

fn parse_input() -> Vec<Vec<Tile>> {
    io::stdin().lines().map(|line| line.unwrap().chars().map(parse_tile).collect()).collect()
}

fn parse_tile(ch: char) -> Tile {
    match ch {
        '.' => Damaged,
        '|' => UpDown,
        '-' => LeftRight,
        'J' => UpLeft,
        'L' => UpRight,
        '7' => DownLeft,
        'F' => DownRight,
        '#' => Obstruction,
        _ => panic!("Unknown tile: {}", ch),
    }
}
