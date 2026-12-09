use std::io::{self, Read};

fn main() {
    let mut input = String::new();
    io::stdin().read_to_string(&mut input).unwrap();
    println!("{}", solve(&input));
}

fn solve(input: &str) -> String {
    let mut lines = input.split("\n");
    let seed = lines.next().unwrap().replace("Seed: ", "");
    let start = lines.next().unwrap().replace("Password start: ", "")
        .parse::<usize>().unwrap();
    let len  = lines.next().unwrap().replace("Password length: ", "")
        .parse::<usize>().unwrap();

    find_password(&seed, start, len)
}

fn find_password(seed: &str, start: usize, len: usize) -> String {
    let mut extended = seed.chars().collect::<Vec<char>>();
    let mut step = 1;

    while extended.len() < start + len {
        for j in 0..step {
            extended.push(extended[step + (step - j) - 2])
        }

        step += 1;
    }

    extended.iter().skip(start - 1).take(len).collect()
}

#[test]
fn test_find_password_example() {
    assert_eq!("dceacbed", find_password("abcde", 60, 8));
}
