use std::collections::{HashSet, VecDeque};
use std::io::{self, Read};

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{}", solve(&(input.trim_end())));
}

#[derive(PartialEq, Eq, Hash, Debug, Clone)]
struct XY {
    x: isize,
    y: isize,
}

impl XY {
    fn new(x: isize, y: isize) -> XY {
        XY { x, y }
    }
}

struct Region {
    walls: HashSet<XY>,
    robots: HashSet<XY>,
    shelters: HashSet<XY>
}

fn solve(input: &str) -> usize {
    input.split("\n\n")
        .map(|s| solve_region(&parse_region(s)))
        .product()
}

#[test]
fn test_solve() {
    let input = "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################

#########################
#@..#.#@....#@..#.#@....#
#.###.#.#####.#.#.#####.#
#.....#.#...#.#.#.#.#...#
#####.#.#.###.###.#.#.###
#....S#....S#....S#....S#
#########################

#########################
#@..#...#@....#.#@......#
#.#.#.#.#.#####.#.#.#####
#.#...#.#.#.....#.#.....#
#.#######.#.###.#.#####.#
#...#...#.#...#.#.#...#.#
#.#.#.###.###.#.#.###.#.#
#.#....S#.....#S#...#..S#
#########################";
    assert_eq!(48384, solve(input));
}

fn solve_region(region: &Region) -> usize {
    let mut robots = region.robots.clone();
    let mut n_moves: usize = 0;

    while robots != region.shelters {
        let robot = robots.iter()
            .filter(|r| !region.shelters.contains(r))
            .next().unwrap().clone();
        robots.remove(&robot);
        let (shelter, path_len) = to_shelter(
            robot, &region.walls, &region.shelters, &robots);
        robots.insert(shelter);
        n_moves += path_len;
    }

    n_moves
}

fn to_shelter(
    start: XY,
    walls: &HashSet<XY>,
    shelters: &HashSet<XY>,
    other_robots: &HashSet<XY>
) -> (XY, usize) {
    let mut frontier = VecDeque::<(XY, usize)>::new();
    let mut visited = HashSet::<XY>::new();
    frontier.push_back((start, 0));
    let deltas = vec![
        XY::new(-1, 0), XY::new(1, 0),
        XY::new(0, -1), XY::new(0, 1)
    ];

    while let Some((pos, len)) = frontier.pop_front() {
        if !visited.contains(&pos) {
            if shelters.contains(&pos) {
                return (pos, len);
            } else if !walls.contains(&pos) && !other_robots.contains(&pos) {
                for d in &deltas {
                    let nc = XY::new(pos.x + d.x, pos.y + d.y);
                    frontier.push_back((nc, len + 1));
                }
            }

            visited.insert(pos);
        }
    }

    panic!("Didn't find shelter");
}

#[test]
fn test_solve_region() {
    let input = "###################
#@#...#@....#@....#
#.#.#.#.###.#.#####
#...#.#.#.#.#.#...#
#.#####.#.#.#.#.#.#
#....S#...#S#...#S#
###################";
    let region = parse_region(input);
    assert_eq!(28, solve_region(&region));
}

fn parse_region(input: &str) -> Region {
    let chars: Vec<Vec<char>> = input.lines()
        .map(|line| line.chars().collect())
        .collect();
    let width = chars[0].len();
    let height = chars.len();
    let mut walls = HashSet::<XY>::new();
    let mut robots = HashSet::<XY>::new();
    let mut shelters = HashSet::<XY>::new();

    for y in 0..height {
        for x in 0..width {
            let coord = XY::new(x as isize, y as isize);
            match chars[y][x] {
                '#' => { walls.insert(coord); },
                '@' => { robots.insert(coord); },
                'S' => { shelters.insert(coord); },
                _ => {}
            }
        }
    }

    Region { walls, robots, shelters }
}
