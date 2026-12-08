use std::collections::HashMap;
use std::io::{self, Read};

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{:#?}", solve(&(input.trim_end())));
}


// Either a coordinate or a delta
#[derive(PartialEq, Eq, Hash, Debug, Copy, Clone)]
struct XY {
    x: i32,
    y: i32,
}

impl XY {
    fn new(x: i32, y: i32) -> XY {
        XY { x, y }
    }

    fn parse(s: &str) -> XY {
        let mut nums = s.split(",")
            .map(|t| t.parse::<i32>().unwrap());
        let x = nums.next().unwrap();
        let y = nums.next().unwrap();
        XY { x, y}
    }
}


enum Instruction<'a> {
    Absolute(XY),
    Relative(&'a str, XY),
    Between(&'a str, &'a str),
}


fn solve(input: &str) -> XY {
    let instructions = parse(input);
    locate(&instructions, "SHOVEL")
}

fn parse<'a>(input: &'a str) -> HashMap<&'a str, Instruction<'a>> {
    let mut result = HashMap::<&str, Instruction>::new();

    for line in input.lines() {
        let tokens = line.split(" ").collect::<Vec<&str>>();
        let dest = tokens[0];

        let ins = if tokens[2] == "at" {
            Instruction::Absolute(XY::parse(tokens[3]))
        } else if tokens[3] == "from" {
            Instruction::Relative(tokens[4], XY::parse(tokens[2]))
        } else if tokens[2] == "between" {
            Instruction::Between(tokens[3], tokens[5])
        } else {
            panic!("Can't parse line: {}", line);
        };

        result.insert(dest, ins);
    }

    result
}

fn locate<'a>(instructions: &HashMap<&'a str, Instruction<'a>>, dest: &str) -> XY {
    match instructions.get(dest).unwrap() {
        Instruction::Absolute(coord) => *coord,
        Instruction::Relative(base, delta) => {
            let c = locate(&instructions, base);
            XY::new(c.x + delta.x, c.y + delta.y)
        },
        Instruction::Between(a, b) => {
            let ac = locate(&instructions, a);
            let bc = locate(&instructions, b);
            XY::new(midpoint(ac.x, bc.x), midpoint(ac.y, bc.y))
        }
    }
}

fn midpoint(a: i32, b: i32) -> i32 {
    let offset = (a - b).abs() / 2;
    if a < b {
        a + offset
    } else {
        b + offset
    }
}
