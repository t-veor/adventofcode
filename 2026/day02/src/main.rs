use utils::read_input_file;

const COLORS: &[u8] = b"roygbv";

fn parse_waypoints(s: &str) -> Vec<i32> {
    s.bytes()
        .filter_map(|c| COLORS.iter().position(|&b| b == c).map(|i| i as i32))
        .collect()
}

// like rem_euclid, but maps 0 to n instead
fn rem_clock(x: i32, d: i32) -> i32 {
    let r = x.rem_euclid(d);
    if r == 0 { d } else { r }
}

fn distance(waypoints: &[i32]) -> i32 {
    [0].iter()
        .chain(waypoints)
        .zip(waypoints)
        .map(|(a, b)| rem_clock(b - a, COLORS.len() as _))
        .sum::<i32>()
}

fn reorder(waypoints: &[i32]) -> Vec<i32> {
    let mut waypoints = waypoints.to_vec();
    waypoints.sort_by_key(|&x| -rem_clock(x, COLORS.len() as _));
    waypoints
}

fn star1(waypoints: &[i32]) -> i32 {
    distance(waypoints)
}

fn star2(waypoints: &[i32]) -> i32 {
    distance(&reorder(waypoints))
}

fn main() {
    let input = read_input_file!();
    let waypoints = parse_waypoints(&input);

    println!("{}", star1(&waypoints));
    println!("{}", star2(&waypoints));
}
