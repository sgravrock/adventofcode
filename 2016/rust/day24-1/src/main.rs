use std::collections::{HashMap, HashSet};
use std::cmp;
use std::io;
use std::io::Read;

fn main() {
	 let mut input = String::new();
	 io::stdin().read_to_string(&mut input);
	 println!("{:?}", solve(&input));
}

type Coord = (usize, usize); // (x, y)

struct Maze {
	edges: Vec<Edge>,
	nodes: HashMap<u32, Coord>,
}

#[derive(PartialEq, Eq, PartialOrd, Ord, Debug)]
struct Edge {
	a: Coord,
	b: Coord,
	cost: usize
}

impl Edge {
	fn new(a: Coord, b: Coord) -> Edge {
		Edge {
			a: a, b: b,
			// Only one axis should be nonzero,
			// but we don't really need to check that.
			cost: ((a.0 as isize) - (b.0 as isize)).abs() as usize +
				((a.1 as isize) - (b.1 as isize)).abs() as usize,
		}
	}

	fn other(&self, c: Coord) -> Option<Coord> {
		if self.a == c {
			Some(self.b)
		} else if self.b == c {
			Some(self.a)
		} else {
			None
		}
	}
}

fn parse(input: &str) -> Maze {
	let grid: Vec<Vec<char>>  = input.split("\n")
		.map(|line| line.chars().collect())
		.collect();
	let mut edges = Vec::<Edge>::new();
	let mut nodes = HashMap::<u32, Coord>::new();

	for (y, row) in grid.iter().enumerate() {
		for (x, c) in row.iter().enumerate() {
			let pos = (x, y);

			match c.to_digit(10) {
				Some(n) => {
					nodes.insert(n, pos);

					// Find edges to previous nodes in the same column and row
					match prev_node_in_row(&row, pos) {
						Some(prev) => edges.push(Edge::new(pos, prev)),
						None => {},
					}

					match prev_node_in_col(&grid, pos) {
						Some(prev) => edges.push(Edge::new(pos, prev)),
						None => {},
					}

				},
				None => {},
			}
		}
	}
	
	Maze{edges, nodes}
}

fn prev_node_in_row(row: &Vec<char>, pos: Coord) -> Option<Coord> {
	for px in (0..pos.0).rev() {
		let pc = row[px];

		match pc.to_digit(10) {
			Some(_) => return Some((px, pos.1)),
			None => {
				if pc == '#' {
					return None;
				}
			},
		}
	}

	None
}

fn prev_node_in_col(grid: &Vec<Vec<char>>, pos: Coord) -> Option<Coord> {
	for py in (0..pos.1).rev() {
		let pc = grid[py][pos.0];

		match pc.to_digit(10) {
			Some(_) => return Some((pos.0, py)),
			None => {
				if pc == '#' {
					return None;
				}
			},
		}
	}

	None
}

#[test]
fn test_parse() {
	let input = "###########
#0.1.....2#
#.#######.#
#4.......3#
###########";
	let mut expected_edges = vec![
		Edge::new((3, 1), (1, 1)),
		Edge::new((9, 1), (3, 1)),
		Edge::new((1, 3), (1, 1)),
		Edge::new((9, 3), (1, 3)),
		Edge::new((9, 3), (9, 1)),
	];
	expected_edges.sort();
	let expected_nodes = HashMap::from([
		(0, (1, 1)),
		(1, (3, 1)),
		(2, (9, 1)),
		(3, (9, 3)),
		(4, (1, 3)),
	]);

	let mut actual = parse(input);
	actual.edges.sort();

	assert_eq!(actual.edges, expected_edges);
	assert_eq!(actual.nodes, expected_nodes);
}


fn dijkstra(maze: &Maze, start: Coord) -> HashMap<Coord, usize> {
	let mut unvisited = HashSet::<Coord>::new();
	let mut costs = HashMap::<Coord, usize>::new();

	for c in maze.nodes.values() {
		unvisited.insert(*c);
		costs.insert(*c, usize::MAX);
	}

	costs.insert(start, 0);

	while !unvisited.is_empty() {
		let current = unvisited.iter()
			.min_by_key(|n| costs[n])
			.unwrap().clone();
		unvisited.remove(&current);
		let current_cost = costs[&current];

		for edge in &maze.edges {
			match edge.other(current) {
				Some(dest) => {
					let dc = costs.get_mut(&dest).unwrap();
					*dc = cmp::min(*dc, current_cost + edge.cost)
				},
				None => {}
			}
		}
	}

	costs
}

#[test]
fn test_dijstra() {
	let maze = parse("###########
#0.1.....2#
#.#######.#
#4.......3#
###########");
	let expected = HashMap::from([
		((1, 1), 0),
		((3, 1), 2),
		((9, 1), 8),
		((1, 3), 2),
		((9, 3), 10),
	]);
	
	let actual = dijkstra(&maze, (1, 1));
	
	assert_eq!(actual, expected);
}

fn all_pairs_shortest_paths(maze: &Maze) -> HashMap<(Coord, Coord), usize> {
	let mut result = HashMap::new();

	for start in maze.nodes.values() {
		for (dest, cost) in dijkstra(maze, *start) {
			result.insert((*start, dest), cost);
		}
	}

	result
}

#[test]
fn test_all_pairs_shortest_paths() {
	let maze = parse("###########
#0.1.....2#
#.#######.#
#4.......3#
###########");
	let coord0 = (1, 1);
	let coord1 = (3, 1);
	let coord2 = (9, 1);
	let coord3 = (9, 3);
	let coord4 = (1, 3);
	let expected_raw = [
		((coord0, coord0), 0),
		((coord0, coord1), 2),
		((coord0, coord2), 8),
		((coord0, coord3), 10),
		((coord0, coord4), 2),
		((coord1, coord1), 0),
		((coord1, coord2), 6),
		((coord1, coord3), 8),
		((coord1, coord4), 4),
		((coord2, coord2), 0),
		((coord2, coord3), 2),
		((coord2, coord4), 10),
		((coord3, coord3), 0),
		((coord3, coord4), 8),
		((coord4, coord4), 0),
	];
	let mut expected = HashMap::<(Coord, Coord), usize>::new();
	for ((a, b), dist) in expected_raw {
		expected.insert((a, b), dist);
		expected.insert((b, a), dist);
	}
	
	let actual = all_pairs_shortest_paths(&maze);
	
	assert_eq!(actual, expected);
}

type Dists = Vec<Vec<usize>>;

// Traveling Salesman problem, Held-Karp
// Based on https://rosettacode.org/wiki/Held%E2%80%93Karp_algorithm
// and modified to not return to the start
fn open_tsp(dists: &Dists) -> (Vec<u32>, usize) {
	let num_nodes = dists.len();
	let num_subsets = 2_usize.pow(num_nodes as u32);

	// costs[subset][n] is the minimum cost to reach all nodes in subset,
	// ending at n
	let mut costs: Vec<Vec<usize>> = (0..=num_subsets).map(|_|
		(0..=num_nodes).map(|_| usize::MAX).collect()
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
					if costs[prev_subset][k] != usize::MAX {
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
	let mut min_cost = usize::MAX;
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


fn solve(input: &str) -> (Vec<u32>, usize) {
	let maze = parse(input);
	let dists_hash = all_pairs_shortest_paths(&maze);
	let num_nodes = maze.nodes.len();

	// Convert between representations. (Ooops.)
	let mut dists_vec = Vec::<Vec<usize>>::with_capacity(num_nodes);

	for a in 0..num_nodes {
		let mut row = Vec::<usize>::with_capacity(num_nodes);
		let ac = maze.nodes[&(a as u32)];

		for b in 0..num_nodes {
			let bc = maze.nodes[&(b as u32)];
			row.push(dists_hash[&(ac, bc)]);
		}

		dists_vec.push(row);
	}

	open_tsp(&dists_vec)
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
