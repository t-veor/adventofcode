use std::collections::HashMap;

use utils::read_input_file;

fn parse_input(input: &str) -> Vec<i32> {
    input
        .trim()
        .lines()
        .map(|line| line.parse().unwrap())
        .collect()
}

fn freqs(values: &[i32]) -> HashMap<i32, i32> {
    let mut result = HashMap::new();

    for &x in values {
        *result.entry(x).or_default() += 1;
    }

    result
}

fn star1(values: &[i32]) -> i32 {
    let mut counts_values: Vec<_> = freqs(values)
        .into_iter()
        .map(|(x, count)| (-count, x))
        .collect();

    counts_values.sort();

    counts_values
        .into_iter()
        .map(|(_count, x)| x)
        .take(3)
        .product()
}

fn star2(values: &[i32]) -> i32 {
    let mut counts_values: Vec<_> = freqs(values)
        .into_iter()
        .map(|(x, count)| (count, x))
        .collect();

    counts_values.sort();

    counts_values
        .into_iter()
        .map(|(_count, x)| x)
        .take(3)
        .product()
}

fn main() {
    let input = read_input_file!();
    let instructions = parse_input(&input);

    println!("{}", star1(&instructions));
    println!("{}", star2(&instructions));
}
