use std::collections::{HashMap, HashSet, VecDeque};
use std::io;
use std::io::Read;

fn main() {
	 let mut input = String::new();
	 io::stdin().read_to_string(&mut input).unwrap();
	 println!("{:?}", solve(&input));
}

// Coords are (x, y)
type Coord = (usize, usize);
type Dists = Vec<Vec<u32>>;

#[derive(PartialEq, Eq, PartialOrd, Ord, Debug)]
struct Maze {
	num_nodes: usize,
	start: Coord,
	cells: Vec<Vec<Cell>>,
}

#[derive(PartialEq, Eq, PartialOrd, Ord, Debug)]
enum Cell {
	Wall,
	Empty,
	Node(u32),
}

fn parse(input: &str) -> Maze {
	let cells: Vec<Vec<Cell>> = input
		.split("\n")
		.map(|line| {
			line.chars()
				.map(|c| {
					if c == '#' {
						Cell::Wall
					} else if c == '.' {
						Cell::Empty
					} else {
						match c.to_digit(10) {
							Some(n) => Cell::Node(n),
							None => panic!("invalid input char {}", c)
						}
					}
				})
				.collect()
		})
		.collect();

	let mut num_nodes: usize = 0;
	let mut start: Option<Coord> = None;

	for (y, row) in cells.iter().enumerate() {
		for (x, cell) in row.iter().enumerate() {
			match cell {
				Cell::Node(n) => {
					num_nodes += 1;

					if *n == 0 {
						start = Some((x, y));
					}
				},
				_ => {}
			}
		}
	}

	Maze { cells, num_nodes, start: start.unwrap() }
}

#[test]
fn test_parse() {
	let input = "#####
#0.1#
#4.3#
#####";
	let expected = Maze {
		num_nodes: 4,
		start: (1, 1),
		cells: vec![
			vec![Cell::Wall, Cell::Wall,    Cell::Wall,  Cell::Wall,    Cell::Wall],
			vec![Cell::Wall, Cell::Node(0), Cell::Empty, Cell::Node(1), Cell::Wall],
			vec![Cell::Wall, Cell::Node(4), Cell::Empty, Cell::Node(3), Cell::Wall],
			vec![Cell::Wall, Cell::Wall,    Cell::Wall,  Cell::Wall,    Cell::Wall],
		],
	};
	let actual = parse(input);
	assert_eq!(actual, expected);
}


fn shortest_paths(maze: &Maze, start: Coord) -> Vec<u32> {
	// Flood fill, to allow paths that go around corners

	let mut visited_cells = HashSet::<Coord>::new();
	let mut node_dists: Vec<u32> = (0..maze.num_nodes)
		.map(|_| u32::MAX)
		.collect();
	// Elements are (coord to visit, previous distance)
	let mut frontier = VecDeque::<(Coord, i32)>::new();
	frontier.push_back(((start.0, start.1), -1));

	while let Some((coord, pd)) = frontier.pop_front() {
		let d = pd + 1;

		if !visited_cells.insert(coord) {
			continue; // already visited
		}

		let (x, y) = coord;
		let visitable = match maze.cells[y][x] {
			Cell::Node(n) => {
				node_dists[n as usize] = d as u32;
				true
			},
			Cell::Empty => true,
			Cell::Wall => false,
		};

		if visitable {
			frontier.push_back(((x - 1, y), d));
			frontier.push_back(((x, y - 1), d));
			frontier.push_back(((x + 1, y), d));
			frontier.push_back(((x, y + 1), d));
		}
	}

	node_dists
}

#[test]
fn test_shortest_paths_angles() {
	let maze = parse("######
#0..1#
#.#.##
#3..2#
#####");
	let expected = vec![3, 0, 4, 5];
	let actual = shortest_paths(&maze, (4, 1));
	assert_eq!(actual, expected);
}

fn all_pairs_shortest_paths(maze: &Maze) -> Dists {
	let mut node_coords = HashMap::<u32, Coord>::new();

	for (y, row) in maze.cells.iter().enumerate() {
		for (x, cell) in row.iter().enumerate() {
			if let Cell::Node(n) = cell {
				node_coords.insert(*n, (x, y));
			}
		}
	}

	let mut result = Vec::<Vec<u32>>::with_capacity(maze.num_nodes);

	for i in 0..maze.num_nodes {
		result.push(Vec::with_capacity(maze.num_nodes));
		let start = node_coords.get(&(i as u32)).unwrap();
		let from_i = shortest_paths(maze, *start);

		for j in 0..maze.num_nodes {
			result[i].push(from_i[j]);
		}
	}

	result
}

#[test]
fn test_all_pairs_shortest_paths() {
	let maze = parse("######
#0..1#
#.#.##
#3..2#
#####");
	let expected = vec![
		vec![0, 3, 5, 2],
		vec![3, 0, 4, 5],
		vec![5, 4, 0, 3],
		vec![2, 5, 3, 0],
	];
	let actual = all_pairs_shortest_paths(&maze);
	assert_eq!(actual, expected);
}

// Traveling Salesman problem, Held-Karp
// Based on https://rosettacode.org/wiki/Held%E2%80%93Karp_algorithm
// and modified to not return to the start
fn open_tsp(dists: &Dists) -> (Vec<u32>, u32) {
	let num_nodes = dists.len();
	let num_subsets = 2_usize.pow(num_nodes as u32);

	// costs[subset][n] is the minimum cost to reach all nodes in subset,
	// ending at n
	let mut costs: Dists = (0..=num_subsets).map(|_|
		(0..=num_nodes).map(|_| u32::MAX).collect()
	).collect();

	// parents[subset][n] is the coordinate of the node before n in the best
	// path through subset to node n.
	let mut parents: Vec<Vec<Option<u32>>> = (0..=num_subsets).map(|_|
		(0..=num_nodes).map(|_| None).collect()
	).collect();

	// Base case: The subset containing only node 0 (1 << 0) is reachable in
	// 0 steps
	costs[1][0] = 0;

	for subset in 1..num_subsets {
		// Path must start at node 0
		if (subset & 1) == 0 {
			continue;
		}

		for j in 1..num_nodes {
			// j must be in the subset
			if (subset & (1 << j)) == 0 {
				continue;
			}

			let prev_subset = subset ^ (1 << j);

			for k in 0..num_nodes {
				if (prev_subset & (1 << k)) != 0 {
					if costs[prev_subset][k] != u32::MAX {
						let cost = costs[prev_subset][k] + dists[k][j];

						if cost < costs[subset][j] {
							costs[subset][j] = cost;
							parents[subset][j] = Some(k as u32);
						}
					}
				}
			}
		}
	}

	let full_set = (1 << num_nodes) - 1;
	let mut min_cost = u32::MAX;
	let mut last: Option<u32> = None;

	for j in 1..num_nodes {
		let cost = costs[full_set][j];
		if cost < min_cost {
			min_cost = cost;
			last = Some(j as u32);
		}
	}

	// Reconstruct the path
	let mut path = Vec::<u32>::new();
	let mut subset = full_set;
	let mut curr = last;
	let mut prev: Option<u32>;

	while curr.is_some() {
		let c = curr.unwrap();
		path.push(c);
		prev = parents[subset][c as usize];
		subset ^= 1 << c;
		curr = prev;
	}

	path.reverse();
	(path, min_cost)
}

#[test]
fn test_open_tsp() {
	let dists: Dists = vec![
		vec![0, 2, 8, 10, 2],
		vec![2, 0, 6, 8, 4],
		vec![8, 6, 0, 2, 10],
		vec![10, 8, 2, 0, 8],
		vec![2, 4, 10, 8, 0],
	];

	let (path, cost) = open_tsp(&dists);
	
	assert_eq!(path, vec![0, 4, 1, 2, 3]);
	assert_eq!(cost, 14);
}


fn solve(input: &str) -> (Vec<u32>, u32) {
	let maze = parse(input);
	let dists = all_pairs_shortest_paths(&maze);
	open_tsp(&dists)
}


#[test]
fn test_solve() {
	let input = "###########
#0.1.....2#
#.#######.#
#4.......3#
###########";

	let (path, cost) = solve(input);
	
	assert_eq!(path, vec![0, 4, 1, 2, 3]);
	assert_eq!(cost, 14);
}
