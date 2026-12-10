use utils::{
    grid::{DenseGrid, OrthoDir, von_neumann_neighbors},
    pathfinding::a_star,
    read_input_file,
};

fn parse(input: &str) -> Vec<DenseGrid<char>> {
    input
        .split("\n\n")
        .map(DenseGrid::from_str_chars)
        .collect::<Option<_>>()
        .unwrap()
}

fn bfs_distances(grid: &DenseGrid<char>) -> DenseGrid<i32> {
    let mut dist = DenseGrid::new(grid.size(), |_| i32::MAX);

    let ends: Vec<_> = grid
        .items()
        .filter_map(|(pos, &val)| (val == 'S').then_some(pos))
        .collect();

    let mut frontier = ends;
    let mut next_frontier = Vec::new();

    let mut d = 0;
    while !frontier.is_empty() {
        while let Some(p) = frontier.pop() {
            if matches!(grid.get(p), Some('#') | None) || dist[p] < i32::MAX {
                continue;
            }

            dist[p] = d;
            for n in von_neumann_neighbors(p) {
                next_frontier.push(n);
            }
        }

        std::mem::swap(&mut frontier, &mut next_frontier);
        d += 1;
    }

    dist
}

fn simultaneous_pathfind(grid: &DenseGrid<char>, dist: &DenseGrid<i32>) -> i64 {
    let starts: Vec<_> = grid
        .items()
        .filter_map(|(pos, &val)| (val == '@').then_some(pos))
        .collect();

    let (length, _) = a_star(
        starts,
        |ps| ps.iter().all(|&p| dist[p] == 0),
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
        |ps| ps.iter().map(|&p| dist[p] as i64).max().unwrap(),
    )
    .unwrap();

    length
}

fn star1(grids: &[DenseGrid<char>]) -> i64 {
    grids
        .iter()
        .map(|grid| {
            let dist = bfs_distances(grid);
            grid.items()
                .filter_map(|(pos, &val)| (val == '@').then_some(pos))
                .map(|pos| dist[pos] as i64)
                .sum::<i64>()
        })
        .product()
}

fn star2(grids: &[DenseGrid<char>]) -> i64 {
    grids
        .iter()
        .map(|grid| {
            let dist = bfs_distances(grid);
            simultaneous_pathfind(grid, &dist)
        })
        .product()
}

fn main() {
    let input = read_input_file!();
    let grids = parse(&input);

    println!("{}", star1(&grids));
    println!("{}", star2(&grids));
}
