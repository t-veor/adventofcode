use utils::{
    glam::IVec2,
    grid::{DenseGrid, OrthoDir, von_neumann_neighbors},
    pathfinding::{a_star, dijkstra},
    read_input_file,
};

fn parse(input: &str) -> Vec<DenseGrid<char>> {
    input
        .split("\n\n")
        .map(DenseGrid::from_str_chars)
        .collect::<Option<_>>()
        .unwrap()
}

fn simple_pathfind(grid: &DenseGrid<char>) -> (Vec<i64>, Vec<IVec2>) {
    let starts: Vec<_> = grid
        .items()
        .filter_map(|(pos, &val)| (val == '@').then_some(pos))
        .collect();

    let mut lengths = Vec::with_capacity(starts.len());
    let mut ends = Vec::with_capacity(starts.len());

    for start in starts {
        let (len, path) = dijkstra(
            start,
            |p| grid.get(*p) == Some(&'S'),
            |p| {
                von_neumann_neighbors(*p)
                    .into_iter()
                    .filter(|n| !matches!(grid.get(*n), Some('#') | None))
                    .map(|p| (1, p))
                    .collect()
            },
        )
        .unwrap();

        lengths.push(len);
        ends.push(path.last().copied().unwrap());
    }

    (lengths, ends)
}

fn simultaneous_pathfind(grid: &DenseGrid<char>, goals: &[IVec2]) -> i64 {
    let starts: Vec<_> = grid
        .items()
        .filter_map(|(pos, &val)| (val == '@').then_some(pos))
        .collect();

    assert!(!starts.is_empty());
    assert!(starts.len() == goals.len());

    let (length, _) = a_star(
        starts,
        |ps| ps.iter().all(|&p| grid.get(p) == Some(&'S')),
        |ps| {
            let mut children = Vec::with_capacity(4);

            for dir in OrthoDir::ALL {
                let child: Vec<_> = ps
                    .iter()
                    .map(|&p| {
                        let q = p + dir.delta();
                        match grid.get(q) {
                            Some('#') | None => p,
                            _ => q,
                        }
                    })
                    .collect();
                children.push((1, child));
            }

            children
        },
        |ps| {
            ps.iter()
                .zip(goals)
                .map(|(&a, &b)| a.manhattan_distance(b) as i64)
                .max()
                .unwrap()
        },
    )
    .unwrap();

    length
}

fn star1(grids: &[DenseGrid<char>]) -> i64 {
    grids
        .iter()
        .map(simple_pathfind)
        .map(|(lengths, _)| lengths.into_iter().sum::<i64>())
        .product()
}

// This just takes some crunching on my machine but it eventually finishes in ~7s
fn star2(grids: &[DenseGrid<char>]) -> i64 {
    grids
        .iter()
        .map(|grid| {
            let (_, goals) = simple_pathfind(grid);
            simultaneous_pathfind(grid, &goals)
        })
        .product()
}

fn main() {
    let input = read_input_file!();
    let grids = parse(&input);

    println!("{}", star1(&grids));
    println!("{}", star2(&grids));
}
