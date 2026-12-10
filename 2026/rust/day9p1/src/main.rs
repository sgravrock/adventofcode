use std::io::{self, Read};
use std::iter::repeat_n;

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{}", solve(&(input.trim_end())));
}

#[derive(PartialEq, Eq, Debug)]
struct Board {
    cells: Vec<Vec<char>>,
    width: usize,
    height: usize,
}

impl Board {
    fn get(&self, coord: XY) -> Option<&char> {
        if coord.x < 0 || coord.y < 0 {
            None
        } else {
            self.cells.get(coord.y as usize)
                .and_then(|row| row.get(coord.x as usize))
        }
    }
}

#[derive(PartialEq, Eq, Hash, Debug, Copy, Clone)]
struct XY {
    x: isize,
    y: isize,
}

impl XY {
    fn new(x: isize, y: isize) -> XY {
        XY { x, y }
    }

    fn add(&self, other: XY) -> XY {
        XY { x: self.x + other.x, y: self.y + other.y }
    }

    fn add_x(&self, dx: isize) -> XY {
        XY { x: self.x + dx, y: self.y }
    }

    fn add_y(&self, dy: isize) -> XY {
        XY { x: self.x, y: self.y + dy }
    }
}

enum CN { Yes, Maybe, No }

fn solve(input: &str) -> usize {
    let mut board = parse(input);
    fix(&mut board);
    score(&board)
}

fn score(board: &Board) -> usize {
    let mut result = 0;

    for x in 1..board.width {
        for y in 1..board.height {
            let pf = y + (x - 1) * 1000;
            result += pf * match board.cells[y][x] {
                '|' => 2,
                '-' => 3,
                'F' => 5,
                '7' => 7,
                'L' => 11,
                'J' => 13,
                _ => 0
            }
        }
    }

    result
}

#[test]
fn test_solve() {
    let input = "..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........";
    assert_eq!(1853455, solve(input))
}


fn parse(input: &str) -> Board {
    let mut cells: Vec<Vec<char>> = input.lines()
        .map(|line| {
            let mut chars = line.chars().collect::<Vec<char>>();
            chars.insert(0, '#');
            chars.push('#');
            chars
        })
        .collect();
    let width = cells[0].len();
    cells.insert(0, repeat_n('#', width).collect());
    cells.push(repeat_n('#', width).collect());
    let height = cells.len();
    Board { cells, width, height }
}

#[test]
fn test_parse() {
    let input = "F-7
L-J";
    let expected = Board {
        cells: vec![
            vec!['#', '#', '#', '#', '#'],
            vec!['#', 'F', '-', '7', '#'],
            vec!['#', 'L', '-', 'J', '#'],
            vec!['#', '#', '#', '#', '#'],
        ],
        width: 5,
        height: 4
    };
    assert_eq!(expected, parse(input));
}

fn fix(board: &mut Board) {
    let mut done = false;

    while !done {
        done = true;

        for x in 0..board.width {
            for y in 0..board.height {
                if board.cells[y][x] == '.' {
                    let c = XY::new(x as isize, y as isize);
                    if let Some(v) = only_value_for_cell(board, c) {
                        board.cells[y][x] = v;
                        done = false;
                    }
                }
            }
        }
    }
}

fn only_value_for_cell(board: &mut Board, coord: XY) -> Option<char> {
    // top, bottom, left, right
    let cns = (
        connectability(&board, coord, coord.add_y(-1)),
        connectability(&board, coord, coord.add_y(1)),
        connectability(&board, coord, coord.add_x(-1)),
        connectability(&board, coord, coord.add_x(1)),
    );

    match cns {
        (CN::Yes, CN::Yes, _, _) => Some('|'),
        (_, _, CN::Yes, CN::Yes) => Some('-'),
        (CN::Yes, _, CN::Yes, _) => Some('J'),
        (CN::Yes, _, _, CN::Yes) => Some('L'),
        (_, CN::Yes, CN::Yes, _) => Some('7'),
        (_, CN::Yes, _, CN::Yes) => Some('F'),

        (CN::No, CN::No, _, _) => Some('-'),
        (_, _, CN::No, CN::No) => Some('|'),
        (CN::No, _, CN::No, _) => Some('F'),
        (CN::No, _, _, CN::No) => Some('7'),
        (_, CN::No, CN::No, _) => Some('L'),
        (_, CN::No, _, CN::No) => Some('J'),

        _ => None
    }
}

fn connectability(board: &Board, unknown: XY, maybe_known: XY) -> CN {
    // Precondition: unknown and maybe_known are horizontally or vertically adjacent
    match board.get(maybe_known).unwrap() {
        '.' => CN::Maybe,
        '#' => CN::No,
        v => {
            let ok = match v {
                'F' => unknown.x == maybe_known.x + 1 || unknown.y == maybe_known.y + 1,
                'L' => unknown.x == maybe_known.x + 1 || unknown.y == maybe_known.y - 1,
                '7' => unknown.x == maybe_known.x - 1 || unknown.y == maybe_known.y + 1,
                'J' => unknown.x == maybe_known.x - 1 || unknown.y == maybe_known.y - 1,
                '|' => unknown.y != maybe_known.y,
                '-' => unknown.x != maybe_known.x,
                _ => panic!("Unexpected value at {:?}", maybe_known)
            };
            if ok { CN::Yes } else { CN::No }
        }
    }
}

#[test]
fn test_fix() {
    let mut board = parse("..........
.|.F..|...
..|....-..
...L.F-..J
L...#...-.
.....-...|
..7#L..|..
|.........
..||..-.-.
..........");
    let expected = parse("F7F-.....7
|||F..|L..
..||FJL-..
...LJF-..J
L..7#L..-7
F..JF-.F7|
|F7#L..|||
|||F...JLJ
||||..---7
LJLJL----J");
    fix(&mut board);
    assert_eq!(expected, board);
}

#[test]
fn test_fix_smaller() {
    let mut board = parse("...#..
......
F...F.
L..7..
......
...#..");
    let expected = parse("F-7#F7
L.....
F..JF.
L..7..
F.....
L-J#LJ");
    fix(&mut board);
    assert_eq!(expected, board);
}
