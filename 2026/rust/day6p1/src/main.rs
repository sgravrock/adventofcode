use std::collections::{HashMap, HashSet, VecDeque};
use std::io::{self, Read};
use bimap::BiMap;

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{}", solve(&(input.trim_end())));
}

type ID = i32;

#[derive(PartialEq, Eq, Hash, Debug, Copy, Clone)]
struct Coord {
    x: usize,
    y: usize,
}

impl Coord {
    fn new(x: usize, y: usize) -> Coord {
        Coord { x, y }
    }

    fn in_bounds_neighbors(&self, edge_len: usize) -> Vec<Coord> {
        let deltas =[(0, -1isize), (0, 1), (-1isize, 0), (1, 0)];
        deltas.iter()
            .map(|d| (self.x as isize + d.0, self.y as isize + d.1))
            .filter(|(x, y)| *x >= 0 && *y >= 0 && *x < edge_len as isize && *y < edge_len as isize)
            .map (|(x, y)| Coord::new(x as usize, y as usize))
            .collect()
    }

    fn is_neighbor_of(&self, other: &Coord) -> bool {
        let xd = ((self.x as isize) - (other.x as isize)).abs();
        let yd = ((self.y as isize) - (other.y as isize)).abs();
        (xd == 0 && yd == 1) || (yd == 0 && xd == 1)
    }
}

struct ManualEntry {
    id: ID,
    neighbors: HashSet<ID>,
}

impl ManualEntry {
    fn parse_many(input: &str) -> Vec<ManualEntry> {
        input.lines().map(ManualEntry::parse).collect()
    }

    fn parse(line: &str) -> ManualEntry {
        let mut top_chunks = line.split("-");
        let id = top_chunks.next().unwrap()
            .parse::<ID>().unwrap();
        let neighbors = top_chunks.next().unwrap()
            .split(",")
            .map(|chunk| chunk.parse::<ID>().unwrap())
            .collect();
        ManualEntry { id, neighbors }
    }
}

fn solve(input: &str) -> ID {
    let manual = ManualEntry::parse_many(input);
    let adjacencies = to_adjacencies(&manual);
    let grid = place_all(&adjacencies);
    let c: usize = grid.len().isqrt() / 2;
    *(grid.get_by_left(&Coord::new(c, c)).unwrap())
}

#[test]
fn test_solve_sample() {
    assert_eq!(6, solve(sample_input()));
}

fn to_adjacencies(manual: &Vec<ManualEntry>) -> HashMap<ID, HashSet<ID>> {
    let mut result = HashMap::<ID, HashSet<ID>>::new();

    for entry in manual {
        for dest in &entry.neighbors {
            result.entry(entry.id).or_insert_with(||HashSet::new()).insert(*dest);
            result.entry(*dest).or_insert_with(||HashSet::new()).insert(entry.id);
        }
    }

    result
}

fn place_all(adjacencies: &HashMap<ID, HashSet<ID>>) -> BiMap<Coord, ID> {
    let edge_len = adjacencies.len().isqrt();
    let mut result = BiMap::<Coord, ID>::new();
    let mut frontier = VecDeque::<ID>::new();
    frontier.push_back(find_corner(adjacencies));

    while let Some(id_to_place) = frontier.pop_front() {
        if result.contains_right(&id_to_place) {
            continue;
        }

        println!("processing {:#?}", id_to_place);
        println!("frontier: {:?}", frontier);
        println!("placed so far:");
        print_grid(&result);

        let mut placed_neighbors = Vec::<ID>::new();
        let mut unplaced_neighbors = Vec::<ID>::new();

        for nid in &adjacencies[&id_to_place] {
            if result.contains_right(&nid) {
                placed_neighbors.push(*nid);
            } else {
                unplaced_neighbors.push(*nid);
            }
        }

        let nplaced = result.len();
        let dest = if nplaced == 0 {
            // First node. Any corner will do.
            Coord::new(0, 0)
        } else if nplaced == 1 {
            // Second node. Either space next to the first will do.
            Coord::new(1, 0)
        } else {
            // Any other node. Already-placed neighbors should limit to
            // one possible placement.
            // For example, suppose we're about to place node 4 with neighbors
            // 2 and 5, and 1-3 are already placed:
            // 1--2--a
            // |  |
            // 3--b
            // a and b are candidates because they're vacant neighbors of 2.
            // b can be eliminated because 3 is its neighbor, but isn't a valid
            // neighbor of 4.
            assert!(placed_neighbors.len() > 0,
                "node has no already-placed neighbors");
            assert!(placed_neighbors.len() <= 2,
                "node has too many already-placed neighbors");

            // TODO: refactor this if it works
            let ncs = result.get_by_right(&placed_neighbors[0]).unwrap()
                .in_bounds_neighbors(edge_len);
            let candidates: Vec<&Coord> = if placed_neighbors.len() == 1 {
                println!("in the one neighbor case");
                ncs.iter()
                    .filter(|c| result.get_by_left(c).is_none())
                    .filter(|c| {
                        // Must have no other placed neighbors
                        // TODO: might this work for the other branch?
                        c.in_bounds_neighbors(edge_len).iter()
                            .all(|c2| match result.get_by_left(c2) {
                                None => true,
                                Some(id) => *id == placed_neighbors[0],
                            })
                    })
                    .collect()
            } else {
                println!("in the two-neighbor case");
                ncs.iter()
                    .filter(|c| result.get_by_left(c).is_none())
                    .filter(|c| {
                        c.is_neighbor_of(result.get_by_right(&placed_neighbors[1]).unwrap())
                    })
                    .collect()
            };

            if candidates.len() != 1 {
                println!("too few/many candidate placements for {}", id_to_place);
                println!("candidates: {:?}", candidates);
                println!("placed neighbors: {:?}", placed_neighbors);
                panic!("fail.");
            }


            *(candidates[0])
        };

        result.insert(dest, id_to_place);

        for id in unplaced_neighbors {
            frontier.push_back(id);
        }

        println!("placed {} at x={} y={}", id_to_place, dest.x, dest.y);
    }

    result
}

fn print_grid(grid: &BiMap::<Coord, ID>) {
    if grid.len() == 0 {
        println!("<empty>");
        return;
    }

    let max_x = grid.left_values().map(|c| c.x).max().unwrap();
    let max_y = grid.left_values().map(|c| c.y).max().unwrap();

    for y in 0..=max_y {
        for x in 0..=max_x {
            match grid.get_by_left(&Coord::new(x, y)) {
                Some(id) => print!("{} ", id),
                None => print!("  "),
            }
        }

        println!("");
    }
}

// Returns the corner of the graph with the lowest ID
// (Any corner would do, but choosing one deterministically helps with testing.)
fn find_corner(adjacencies: &HashMap<ID, HashSet<ID>>) -> ID {
    let c = adjacencies.iter()
        .filter_map(|(id, neighbors)| {
            if neighbors.len() == 2 {
                Some(id)
            } else {
                None
            }
        })
        .min().unwrap();
    *c
}


#[test]
fn test_find_corner_sample() {
    let manual = ManualEntry::parse_many(sample_input());
    assert_eq!(2, find_corner(&to_adjacencies(&manual)));
}

fn sample_input() -> &'static str {
    r"7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"
}
