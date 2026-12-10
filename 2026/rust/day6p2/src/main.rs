use std::collections::{HashMap, HashSet, VecDeque};
use std::io::{self, Read};
use bimap::BiMap;

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    let mut requirements = HashMap::new();
    requirements.insert(1, XY::new(47, 30));
    requirements.insert(2, XY::new(29, 59));
    requirements.insert(3, XY::new(56, 35));
    println!("{:?}", solve(&(input.trim_end()), &requirements, 2026));
}

type ID = i32;

#[derive(PartialEq, Eq, Hash, Debug, Copy, Clone)]
struct XY {
    x: isize,
    y: isize,
}

impl XY {
    fn new(x: isize, y: isize) -> XY {
        XY { x, y }
    }

    fn add(&self, other: &XY) -> XY {
        XY { x: self.x + other.x, y: self.y + other.y }
    }

    fn in_bounds_neighbors(&self, edge_len: usize) -> Vec<XY> {
        let deltas = [XY::new(0, -1), XY::new(0, 1), XY::new(-1, 0), XY::new(1, 0)];
        deltas.iter()
            .map(|d| self.add(d))
            .filter(|c| c.x >= 0 && c.y >= 0 && c.x < edge_len as isize && c.y < edge_len as isize)
            .collect()
    }

    fn is_neighbor_of(&self, other: &XY) -> bool {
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

fn solve(input: &str, requirements: &HashMap<ID, XY>, dest: ID) -> Option<XY> {
    let manual = ManualEntry::parse_many(input);
    let adjacencies = to_adjacencies(&manual);
    let max = (adjacencies.len().isqrt() - 1) as isize;
    let starts: Vec<(XY, XY)> = vec![
        // Top left
        (XY::new(0, 0), XY::new(1, 0)),
        (XY::new(0, 0), XY::new(0, 1)),
        // Bottom left
        (XY::new(0, max), XY::new(1, max)),
        (XY::new(0, max), XY::new(0, max-1)),
        // Top right
        (XY::new(max, 0), XY::new(max-1, 0)),
        (XY::new(max, 0), XY::new(max, 1)),
        // Bottom right
        (XY::new(max, max), XY::new(max-1, max)),
        (XY::new(max, max), XY::new(max, max-1)),
    ];

    for start in starts {
        let grid = place_all(&adjacencies, start);
        match offset_to_valid(&grid, requirements) {
            Some(offset) => {
                let actual = grid.get_by_right(&dest).unwrap();
                return Some(actual.add(&offset));
            }
            None => {}
        }
    }

    None
}

#[test]
fn test_solve_sample() {
    let mut requirements = HashMap::new();
    requirements.insert(1, XY::new(11, 20));
    requirements.insert(2, XY::new(10, 22));
    requirements.insert(3, XY::new(12, 20));
    assert_eq!(Some(XY::new(12, 22)),
        solve(sample_input(), &requirements, 7));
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

fn place_all(
    adjacencies: &HashMap<ID, HashSet<ID>>,
    initial_coords:(XY, XY)
) -> BiMap<XY, ID> {
    let edge_len = adjacencies.len().isqrt();
    let mut result = BiMap::<XY, ID>::new();
    let mut frontier = VecDeque::<ID>::new();
    frontier.push_back(find_corner(adjacencies));

    while let Some(id_to_place) = frontier.pop_front() {
        if result.contains_right(&id_to_place) {
            continue;
        }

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
            initial_coords.0
        } else if nplaced == 1 {
            initial_coords.1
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

            let pn1_coord: Option<&XY> = placed_neighbors.get(1)
                .and_then(|id| result.get_by_right(id));
            let ncs = result.get_by_right(&placed_neighbors[0]).unwrap()
                .in_bounds_neighbors(edge_len);
            let candidates: Vec<&XY> = ncs.iter()
                .filter(|c| result.get_by_left(c).is_none())
                .filter(|c| {
                    match pn1_coord {
                        None => {
                            // Only the one placed neighbor.
                            // Must have no other occupied neighbor cells.
                            c.in_bounds_neighbors(edge_len).iter()
                                .all(|c2| match result.get_by_left(c2) {
                                    None => true,
                                    Some(id) => *id == placed_neighbors[0],
                                })
                        }
                        Some(nc) => {
                            // Must be adjacent to the other placed neighbor
                            c.is_neighbor_of(nc)
                        }
                    }
                })
                .collect();

            assert_eq!(1, candidates.len(),
                "too few/many candidate placements for {}", id_to_place);

            *(candidates[0])
        };

        result.insert(dest, id_to_place);

        for id in unplaced_neighbors {
            frontier.push_back(id);
        }
    }

    result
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

fn offset_to_valid(grid: &BiMap<XY, ID>, requirements: &HashMap<ID, XY>) -> Option<XY> {
    let mut maybe_offset: Option<XY> = None;

    for (id, rc) in requirements {
        let actual = grid.get_by_right(id).unwrap();
        let this_offset = XY::new(rc.x - actual.x, rc.y - actual.y);

        match maybe_offset {
            None => {
                // First requirement
                maybe_offset = Some(this_offset);
            },
            Some(prev_offset) => {
                if prev_offset != this_offset {
                    return None;
                }
            }
        }
    }

    maybe_offset
}


#[cfg(test)]
fn sample_input() -> &'static str {
    r"7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3"
}
