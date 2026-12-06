use std::collections::{HashMap, HashSet};

use utils::{
    glam::{IVec2, ivec2},
    read_input_file,
};

type AdjacencyList = HashMap<i32, Vec<i32>>;

fn parse(input: &str) -> AdjacencyList {
    let mut graph = AdjacencyList::new();

    for line in input.trim().lines() {
        let (a, bs) = line.split_once('-').unwrap();
        let a = a.parse().unwrap();
        for b in bs.split(',') {
            let b = b.parse().unwrap();

            graph.entry(a).or_default().push(b);
            graph.entry(b).or_default().push(a);
        }
    }

    graph
}

fn star1(graph: &AdjacencyList) -> i32 {
    // Idea: center of the grid is maximally far from the corners.
    // Corners can be identified by being only degree 2.

    let mut frontier = Vec::new();
    let mut next_frontier = Vec::new();
    let mut seen = HashSet::new();

    for (&i, adj) in graph {
        if adj.len() == 2 {
            frontier.push(i);
            seen.insert(i);
        }
    }

    assert_eq!(frontier.len(), 4, "graph is not a square grid");

    while frontier.len() > 1 {
        while let Some(curr) = frontier.pop() {
            for &child in &graph[&curr] {
                if seen.insert(child) {
                    next_frontier.push(child);
                }
            }
        }

        std::mem::swap(&mut frontier, &mut next_frontier);
    }

    assert_eq!(frontier.len(), 1, "graph is not an odd-side-length square");

    frontier[0]
}

fn star2(graph: &AdjacencyList) -> IVec2 {
    // Oh god. Uh, idea:
    // * Walk all the way around the outside of square, arbitrarily assigning the
    //   coordinates (0, 0) -> (n-1, 0) -> (n-1, n-1) -> (0, n-1) -> (0, 0).
    // * Corners can be identified by being degree 2 and nodes on the edges by being degree 3.
    // * Once the outside has assigned coordinates, repeatedly find nodes for which 2 of its
    //   neighbours coordinates are known.
    //   * If the known coordinates of the neighbours of a node are (x1, y1), (x2, y2), then the
    //     coordinates of this node must be either (x1, y2), or (x2, y1). One of them is a repeat
    //     (necessarily true at the start and then true by induction) so pick the other one.
    //   * Another case -- the known coordinates of the neighbours have the same x coordinate or
    //     the same y coordinate. In this case the neighbours are on opposite sides of the node and
    //     so we take the average as the coordinate of this node.
    // * THEN FINALlLY we have consistent coordinates for all the nodes. But it's not what we want, so
    //   we need to compute an affine transformation of the grid onto the fixed coordinates.
    //
    // This could solve star1 as well, but I'm keeping the simple bfs approach because I think it's
    // pretty elegant.

    let mut coords = assign_perimeter_coords(graph);
    let mut nodes_by_coord = coords.iter().map(|(&a, &b)| (b, a)).collect();

    assign_remaining_coords(graph, &mut coords, &mut nodes_by_coord);
    drop(nodes_by_coord); // not going to bother keeping this up to date anymore

    let coord1 = ivec2(47, 30);
    let coord2 = ivec2(29, 59);
    let coord3 = ivec2(56, 35);

    // let coord1 = ivec2(11, 20);
    // let coord2 = ivec2(10, 22);
    // let coord3 = ivec2(12, 20);

    // OK actually instead of trying to compute the affine transformation, we can do something a bit
    // more ad-hoc.
    // Since coord2 - coord1 is not perfectly diagonal we can simply compare this with our guessed
    // grid to figure out which of the 8 possibilities (rotations + reflection) the graph is offset
    // by.
    let actual_diff = coord2 - coord1;
    let guessed_diff = coords[&2] - coords[&1];

    let rot_once = |v: IVec2| ivec2(-v.y, v.x);
    let reflect = |v: IVec2| ivec2(v.x, -v.y);

    let transforms: [&dyn Fn(IVec2) -> IVec2; _] = [
        &|v| v,
        &|v| rot_once(v),
        &|v| rot_once(rot_once(v)),
        &|v| rot_once(rot_once(rot_once(v))),
        &|v| reflect(v),
        &|v| rot_once(reflect(v)),
        &|v| rot_once(rot_once(reflect(v))),
        &|v| rot_once(rot_once(rot_once(reflect(v)))),
    ];

    let correct_transform = transforms
        .into_iter()
        .find(|f| f(guessed_diff) == actual_diff)
        .expect("grid not consistent with fixed coords");

    coords.values_mut().for_each(|v| *v = correct_transform(*v));

    // Don't have to use coord3, the others should also work, but this silences an unused variable
    // warning
    let offset = coord3 - coords[&3];
    coords.values_mut().for_each(|v| *v += offset);

    coords[&2026]
    // coords[&7]
}

fn assign_perimeter_coords(graph: &AdjacencyList) -> HashMap<i32, IVec2> {
    let n_sq = graph.len();
    let n = n_sq.isqrt();
    assert_eq!(n * n, n_sq, "graph is not a square grid");

    let mut corners = Vec::new();
    let mut perimeter_nodes = HashSet::new();

    for (&i, adj) in graph {
        if adj.len() == 2 {
            corners.push(i);
            perimeter_nodes.insert(i);
        } else if adj.len() == 3 {
            perimeter_nodes.insert(i);
        }
    }

    let start = corners[0];
    let mut perimeter = Vec::new();
    let mut seen = HashSet::new();

    let mut curr = start;
    while !seen.contains(&curr) {
        perimeter.push(curr);
        seen.insert(curr);

        match graph[&curr]
            .iter()
            .find(|i| perimeter_nodes.contains(i) && !seen.contains(i))
        {
            Some(next) => curr = *next,
            None => break,
        }
    }

    let n = n as i32;
    let coordinates: Vec<_> = (0..n - 1)
        .map(|x| ivec2(x, 0))
        .chain((0..n - 1).map(|y| ivec2(n - 1, y)))
        .chain((1..=n - 1).rev().map(|x| ivec2(x, n - 1)))
        .chain((1..=n - 1).rev().map(|y| ivec2(0, y)))
        .collect();

    assert_eq!(
        coordinates.len(),
        perimeter.len(),
        "perimeter not same len as expected??",
    );

    perimeter.into_iter().zip(coordinates).collect()
}

fn assign_remaining_coords(
    graph: &AdjacencyList,
    coords: &mut HashMap<i32, IVec2>,
    nodes_by_coord: &mut HashMap<IVec2, i32>,
) {
    let mut frontier = Vec::new();
    let mut next_frontier = Vec::new();

    for (&node, children) in graph {
        if !coords.contains_key(&node)
            && children.iter().filter(|c| coords.contains_key(c)).count() >= 2
        {
            frontier.push(node);
        }
    }

    while !frontier.is_empty() {
        while let Some(node) = frontier.pop() {
            if coords.contains_key(&node) {
                continue;
            }

            let neighbour_coords: Vec<_> =
                graph[&node].iter().filter_map(|c| coords.get(c)).collect();
            assert!(neighbour_coords.len() >= 2, "inconsistent graph??");

            let (a, b) = (neighbour_coords[0], neighbour_coords[1]);
            let coord = if a.x == b.x || a.y == b.y {
                (a + b) / 2
            } else {
                let c = ivec2(a.x, b.y);
                let d = ivec2(b.x, a.y);

                if nodes_by_coord.contains_key(&c) {
                    d
                } else {
                    c
                }
            };

            coords.insert(node, coord);
            nodes_by_coord.insert(coord, node);

            for &neighbor in &graph[&node] {
                if !coords.contains_key(&neighbor) {
                    next_frontier.push(neighbor);
                }
            }
        }

        std::mem::swap(&mut frontier, &mut next_frontier);
    }
}

fn main() {
    let input = read_input_file!();
    let graph = parse(&input);

    println!("{}", star1(&graph));

    let star2_ans = star2(&graph);
    println!("{},{}", star2_ans.x, star2_ans.y);
}
