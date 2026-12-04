use utils::{glam::ivec2, grid::DenseGrid, read_input_file};

fn parse(s: &str) -> DenseGrid<bool> {
    DenseGrid::read_from_str(s, |_, c| c == '#').expect("invalid grid")
}

fn star1(grid: &DenseGrid<bool>) -> i32 {
    let mut total = 0;

    for y in 0..grid.height() {
        for x in 0..grid.width() {
            for size in 1..(grid.height() - y).min(grid.width() - x) {
                let points = [
                    ivec2(x, y),
                    ivec2(x, y + size),
                    ivec2(x + size, y),
                    ivec2(x + size, y + size),
                ];

                if points
                    .into_iter()
                    .all(|p| grid.get(p).copied().unwrap_or_default())
                {
                    total += 1;
                }
            }
        }
    }

    total
}

// This O(n^4) bullshit just is fast enough
fn star2(grid: &DenseGrid<bool>) -> i32 {
    let mut total = 0;

    for y in 0..grid.height() {
        for x in 0..grid.width() {
            for size in 1..(grid.height() - y).min(grid.width() - x) {
                for offset in 0..size {
                    let points = [
                        ivec2(x + offset, y),
                        ivec2(x + size, y + offset),
                        ivec2(x + size - offset, y + size),
                        ivec2(x, y + size - offset),
                    ];

                    if points
                        .into_iter()
                        .all(|p| grid.get(p).copied().unwrap_or_default())
                    {
                        total += 1;
                    }
                }
            }
        }
    }

    total
}

fn main() {
    let input = read_input_file!();
    let grid = parse(&input);

    println!("{}", star1(&grid));
    println!("{}", star2(&grid));
}
