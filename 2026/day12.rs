use std::collections::{HashMap, HashSet, VecDeque};
use std::hash::Hash;
use std::io;

pub fn main() {
    let (recursive, mundane) = parse_input();
    let mut connections = collect_connections(&mundane);
    for _ in 0..9 {
        let recursive_mazes = recursive.iter().map(
            |(&name, room)| (name, RecursiveMaze { room: room.clone(), connections: connections.clone() })
        ).collect::<HashMap<_, _>>();
        connections = collect_connections(&recursive_mazes);
    }
    let full_distance = connections[&('T', Direction::Left)].iter().find_map(
        |&(dir, distance)| (dir == Direction::Right).then_some(distance)
    ).unwrap();
    println!("{}", full_distance);
}

fn collect_connections<T: SquareMaze>(mazes: &HashMap<char, T>) -> HashMap<(char, Direction), Vec<(Direction, usize)>> {
    let mut connections = HashMap::new();
    mazes.iter().flat_map(
        |(&name, maze)| find_connections(maze).iter().map(
            |&(dir1, dir2, distance)| ((name, dir1), (dir2, distance))
        ).collect::<Vec<_>>()
    ).for_each(
        |((name, dir1), (dir2, distance))| {
            connections.entry((name, dir1)).or_insert_with(Vec::new).push((dir2, distance));
        }
    );
    connections
}

trait SquareMaze {
    type Position: Eq + Copy + Hash;

    fn size(&self) -> usize;
    fn neighbors(&self, position: Self::Position) -> Vec<(Self::Position, usize)>;
    fn entrances(&self) -> Vec<(Direction, Self::Position)>;
}

impl SquareMaze for MundaneRoom {
    type Position = (usize, usize);

    fn size(&self) -> usize {
        self.len()
    }
    fn neighbors(&self, position: Self::Position) -> Vec<(Self::Position, usize)> {
        [Direction::Up, Direction::Left, Direction::Down, Direction::Right].into_iter().filter_map(
            |dir| {
                step(position, dir, self.size()).filter(
                    |&neighbor| self[neighbor.1][neighbor.0] == Tile::Empty
                ).map(|neighbor| (neighbor, 1))
            }
        ).collect()
    }
    fn entrances(&self) -> Vec<(Direction, Self::Position)> {
        let middle = self.size() / 2;
        [
            (Direction::Up, (middle, 0)),
            (Direction::Down, (middle, self.size()-1)),
            (Direction::Left, (0, middle)),
            (Direction::Right, (self.size()-1, middle)),
        ].into_iter().collect()
    }
}

struct RecursiveMaze {
    room: RecursiveRoom,
    connections: HashMap<(char, Direction), Vec<(Direction, usize)>>,
}

impl SquareMaze for RecursiveMaze {
    type Position = (Direction, (usize, usize));

    fn size(&self) -> usize {
        self.room.len()
    }
    fn neighbors(&self, position: Self::Position) -> Vec<(Self::Position, usize)> {
        let room_name = self.room[position.1.1][position.1.0];
        let connections = &self.connections[&(room_name, position.0)];
        let mut neighbors: Vec<_> = connections.iter().map(
            |&(dir, distance)| ((dir, position.1), distance)
        ).collect();
        if let Some(neighbor) = step(position.1, position.0, self.size()).filter(
            |&(x, y)| self.connections.contains_key(&(self.room[y][x], position.0.reverse()))
        ) {
            neighbors.push(((position.0.reverse(), neighbor), 1));
        }
        neighbors
    }
    fn entrances(&self) -> Vec<(Direction, Self::Position)> {
        let middle = self.size() / 2;
        [
            (Direction::Up, (Direction::Up, (middle, 0))),
            (Direction::Down, (Direction::Down, (middle, self.size()-1))),
            (Direction::Left, (Direction::Left, (0, middle))),
            (Direction::Right, (Direction::Right, (self.size()-1, middle))),
        ].into_iter().collect()
    }
}

fn find_connections<T: SquareMaze>(maze: &T) -> Vec<(Direction, Direction, usize)> {
    let entrances = maze.entrances();
    entrances.iter().flat_map(|&(dir, entrance)| entrances.iter().flat_map(
        move |&(dir2, exit)| find_distance(maze, entrance, exit).filter(|_| dir != dir2).map(|d| (dir, dir2, d))
    )).collect()
}

fn find_distance<T: SquareMaze>(maze: &T, start: T::Position, end: T::Position) -> Option<usize> {
    let mut visited = HashSet::new();
    // we don't need Dijkstra here, the input is tame enough
    let mut queue = VecDeque::from([(start, 0)]);
    while let Some((position, distance)) = queue.pop_front() {
        if position == end {
            return Some(distance);
        }
        if visited.contains(&position) {
            continue;
        }
        visited.insert(position);
        maze.neighbors(position).into_iter().for_each(
            |(neighbor, d)| queue.push_back((neighbor, distance + d))
        );
    }
    None
}

fn step(xy: (usize, usize), dir: Direction, size: usize) -> Option<(usize, usize)> {
    let (dx, dy) = dir.offsets();
    let new_x = xy.0 as isize + dx;
    let new_y = xy.1 as isize + dy;
    ((0..size as isize).contains(&new_x) && (0..size as isize).contains(&new_y))
        .then_some((new_x as usize, new_y as usize))
}

#[derive(Eq, PartialEq, Copy, Clone, Hash, Debug)]
enum Direction {
    Up, Left, Down, Right
}

impl Direction {
    fn offsets(&self) -> (isize, isize) {
        match self {
            Direction::Up => (0, -1),
            Direction::Left => (-1, 0),
            Direction::Down => (0, 1),
            Direction::Right => (1, 0),
        }
    }

    fn reverse(&self) -> Direction {
        match self {
            Direction::Up => Direction::Down,
            Direction::Down => Direction::Up,
            Direction::Left => Direction::Right,
            Direction::Right => Direction::Left,
        }
    }
}

#[derive(Eq, PartialEq)]
enum Tile {
    Empty, Wall,
}

type RecursiveRoom = Vec<Vec<char>>;
type MundaneRoom = Vec<Vec<Tile>>;

fn parse_input() -> (HashMap<char, RecursiveRoom>, HashMap<char, MundaneRoom>) {
    let mut recursive = HashMap::new();
    let mut mundane = HashMap::new();
    let mut room_name: char= '?';
    let mut recursive_room: Vec<Vec<char>> = Vec::new();
    let mut mundane_room: Vec<Vec<Tile>> = Vec::new();
    for line in io::stdin().lines() {
        let line = line.unwrap();
        let line = line.trim();
        if line.contains("\"") {
            room_name = line.chars().nth(6).unwrap();
        } else if line.contains(".") || line.contains("#") {
            mundane_room.push(line.chars().map(|ch| if ch == '.' { Tile::Empty } else { Tile::Wall }).collect());
        } else if !line.is_empty() {
            recursive_room.push(line.chars().collect());
        } else if !mundane_room.is_empty() {
            recursive.insert(room_name, recursive_room);
            mundane.insert(room_name, mundane_room);
            recursive_room = Vec::new();
            mundane_room = Vec::new();
        }
    }
    recursive.insert(room_name, recursive_room);
    mundane.insert(room_name, mundane_room);
    (recursive, mundane)
}
