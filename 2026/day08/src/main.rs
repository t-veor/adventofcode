use utils::read_input_file;

fn triangle(n: i64) -> i64 {
    n * (n + 1) / 2
}

fn inverse_triangle(x: i64) -> i64 {
    // Want: n(n+1)/2 <= x
    // => n^2 + n <= 2x
    // => (n + 1/2)^2 - 1/4 <= 2x
    // => (n + 1/2)^2 <= 2x + 1/4
    // => n + 1/2 <= sqrt(2x + 1/4) (under assumption that n >= 0, x >= 0)
    // => n <= sqrt(2x + 1/4) - 1/2
    // => n <= (sqrt(8x + 1) - 1) / 2

    ((8 * x + 1).isqrt() - 1) / 2
}

fn seed_index(i: i64, seed_len: i64) -> i64 {
    if i < seed_len {
        return i;
    }
    let x = i - seed_len;

    let step_idx = inverse_triangle(x);
    let pos_inside_step = x - triangle(inverse_triangle(x));
    let rev_pos_inside_step = step_idx - pos_inside_step;

    seed_index(step_idx + rev_pos_inside_step, seed_len)
}

fn parse(input: &str) -> (&str, i64, i64) {
    let lines: Vec<_> = input
        .lines()
        .map(|l| l.split_once(": ").unwrap().1)
        .collect();
    (
        lines[0],
        lines[1].parse().unwrap(),
        lines[2].parse().unwrap(),
    )
}

fn get_password(seed: &str, start: i64, len: i64) -> String {
    let seed = seed.as_bytes();

    (start - 1..start - 1 + len)
        .map(|i| seed_index(i, seed.len() as _))
        .map(|i| seed[i as usize] as char)
        .collect()
}

fn star1(seed: &str, start: i64, len: i64) -> String {
    get_password(seed, start, len)
}

fn star2(seed: &str, start: i64, len: i64) -> String {
    get_password(seed, start + 100000000000000, len)
}

fn main() {
    let input = read_input_file!();
    let (seed, start, len) = parse(&input);

    println!("{}", star1(seed, start, len));
    println!("{}", star2(seed, start, len));
}
