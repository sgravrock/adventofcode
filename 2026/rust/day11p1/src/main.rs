use std::io::{self, Read};

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{}", solve(&(input.trim_end())));
}

fn solve(input: &str) -> i64 {
    let mut acc = 2026;

    for line in input.lines() {
        let tokens = line.split(" ").collect::<Vec<&str>>();
        let do_it = match tokens.get(7) {
            Some(&"<") => acc < tokens[8].parse::<i64>().unwrap(),
            Some(&">") => acc > tokens[8].parse::<i64>().unwrap(),
            Some(_) => panic!("unrecognized; {}", line),
            None => true
        };

        if do_it {
            acc = match (tokens[2], tokens[3], tokens[4]) {
                ("acc", "+", n) => acc + n.parse::<i64>().unwrap(),
                ("acc", "-", n) => acc - n.parse::<i64>().unwrap(),
                (n, "-", "acc") => n.parse::<i64>().unwrap() - acc,
                _ => panic!("unrecognized; {}", line)
            };
        }
    }

    acc
}

#[test]
fn test_solve_sample() {
    let input = "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359";
    assert_eq!(3545, solve(input));
}
