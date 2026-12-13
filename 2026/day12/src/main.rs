use std::{
    cmp::Ordering,
    collections::{BinaryHeap, HashMap, HashSet},
    hash::Hash,
};

use utils::{
    glam::{I64Vec2, i64vec2, ivec2},
    grid::{DenseGrid, von_neumann_neighbors},
    read_input_file,
};

struct Room {
    recursive: DenseGrid<char>,
    mundane: DenseGrid<char>,
}

fn parse(input: &str) -> HashMap<char, Room> {
    input
        .split("\n\n\n")
        .map(|room| {
            let [room_name, recursive, mundane] = room.split("\n\n").collect::<Vec<_>>()[..] else {
                unreachable!()
            };
            let room_name = room_name.split('"').collect::<Vec<_>>()[1]
                .chars()
                .next()
                .unwrap();

            (
                room_name,
                Room {
                    recursive: DenseGrid::from_str_chars(recursive).unwrap(),
                    mundane: DenseGrid::from_str_chars(mundane).unwrap(),
                },
            )
        })
        .collect()
}

type DistanceMap = HashMap<I64Vec2, Vec<(I64Vec2, i64)>>;

fn multi_goal_dijkstra<S>(
    initial: S,
    is_goal: impl Fn(&S) -> bool,
    expand: impl Fn(&S) -> Vec<(i64, S)>,
) -> Vec<(S, i64)>
where
    S: Clone + Eq + Hash,
{
    let mut expanded = HashSet::new();
    let mut queue = BinaryHeap::new();
    let mut found_goals = Vec::new();

    #[derive(Debug, Clone)]
    struct QueueItem<S> {
        state: S,
        cost: i64,
    }

    impl<S> PartialEq for QueueItem<S> {
        fn eq(&self, other: &Self) -> bool {
            self.cost == other.cost
        }
    }

    impl<S> Eq for QueueItem<S> {}

    impl<S> Ord for QueueItem<S> {
        fn cmp(&self, other: &Self) -> Ordering {
            // Reversed ordering so that the max-heap binary-heap becomes a min-heap
            other.cost.cmp(&self.cost)
        }
    }

    impl<S> PartialOrd for QueueItem<S> {
        fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
            Some(self.cmp(other))
        }
    }

    queue.push(QueueItem {
        state: initial,
        cost: 0,
    });

    while let Some(QueueItem { state, cost }) = queue.pop() {
        if !expanded.insert(state.clone()) {
            continue;
        }

        if is_goal(&state) {
            found_goals.push((state.clone(), cost));
        }

        for (weight, next_state) in expand(&state) {
            let next_cost = cost + weight;

            queue.push(QueueItem {
                state: next_state,
                cost: next_cost,
            })
        }
    }

    found_goals
}

fn dijkstra_mundane(mundane: &DenseGrid<char>) -> DistanceMap {
    let (width, height) = mundane.size();
    assert_eq!(width, height);

    let mut result = DistanceMap::new();

    let exits: Vec<_> = mundane
        .items()
        .filter(|&(pos, &c)| {
            (pos.x == 0 || pos.y == 0 || pos.x == width - 1 || pos.y == height - 1) && c == '.'
        })
        .map(|(pos, _)| pos)
        .collect();

    for &start in exits.iter() {
        let adjacencies = multi_goal_dijkstra(
            start,
            |&pos| pos != start && exits.contains(&pos),
            |&pos| {
                let mut neighbors = Vec::with_capacity(4);

                for neighbor in von_neumann_neighbors(pos) {
                    if mundane.in_bounds(neighbor) && mundane[neighbor] == '.' {
                        neighbors.push((1, neighbor));
                    }
                }

                neighbors
            },
        );

        if !adjacencies.is_empty() {
            result.insert(
                start.as_i64vec2(),
                adjacencies
                    .into_iter()
                    .map(|(pos, dist)| (pos.as_i64vec2(), dist))
                    .collect(),
            );
        }
    }

    result
}

fn dijkstra_recursive(
    recursive: &DenseGrid<char>,
    distmaps: &HashMap<char, DistanceMap>,
    subgrid_size: i64,
) -> DistanceMap {
    let (width, height) = recursive.size();
    assert_eq!(width, height);

    let mut exits = HashSet::new();
    for y in 0..height {
        let left = ivec2(0, y);
        let left_char = recursive[left];
        exits.extend(
            distmaps[&left_char]
                .keys()
                .filter(|pos| pos.x == 0)
                .map(|pos| pos + left.as_i64vec2() * subgrid_size),
        );

        let right = ivec2(width - 1, y);
        let right_char = recursive[right];
        exits.extend(
            distmaps[&right_char]
                .keys()
                .filter(|pos| pos.x == subgrid_size - 1)
                .map(|pos| pos + right.as_i64vec2() * subgrid_size),
        )
    }

    for x in 0..width {
        let up = ivec2(x, 0);
        let up_char = recursive[up];
        exits.extend(
            distmaps[&up_char]
                .keys()
                .filter(|pos| pos.y == 0)
                .map(|pos| pos + up.as_i64vec2() * subgrid_size),
        );

        let down = ivec2(x, height - 1);
        let down_char = recursive[down];
        exits.extend(
            distmaps[&down_char]
                .keys()
                .filter(|pos| pos.y == subgrid_size - 1)
                .map(|pos| pos + down.as_i64vec2() * subgrid_size),
        );
    }

    let mut result = DistanceMap::new();

    for &start in exits.iter() {
        let adjacencies = multi_goal_dijkstra(
            start,
            |&pos| pos != start && exits.contains(&pos),
            |&pos| {
                let mut neighbors = Vec::new();

                let cell_pos = (pos / subgrid_size).as_ivec2();
                let subgrid_pos = pos % subgrid_size;

                if !recursive.in_bounds(cell_pos)
                    || !(0..subgrid_size).contains(&subgrid_pos.x)
                    || !(0..subgrid_size).contains(&subgrid_pos.y)
                {
                    return neighbors;
                }

                // Try stepping to an adjacent exit
                if subgrid_pos.x == 0 {
                    neighbors.push((1, pos - i64vec2(1, 0)));
                }
                if subgrid_pos.x == subgrid_size - 1 {
                    neighbors.push((1, pos + i64vec2(1, 0)));
                }
                if subgrid_pos.y == 0 {
                    neighbors.push((1, pos - i64vec2(0, 1)));
                }
                if subgrid_pos.y == subgrid_size - 1 {
                    neighbors.push((1, pos + i64vec2(0, 1)));
                }

                // Look for connections in current subgrid
                let subgrid_char = recursive[cell_pos];
                for &(other_subpos, dist) in distmaps
                    .get(&subgrid_char)
                    .and_then(|m| m.get(&subgrid_pos))
                    .map(|s| s.as_slice())
                    .unwrap_or_default()
                {
                    neighbors.push((dist, cell_pos.as_i64vec2() * subgrid_size + other_subpos));
                }

                neighbors
            },
        );

        if !adjacencies.is_empty() {
            result.insert(start, adjacencies);
        }
    }

    result
}

fn main() {
    let input = read_input_file!();
    let rooms = parse(&input);

    // OK, thank god the input is nice.
    // I think in the worst case this could be O(n^16) time or something ridiculous

    let mut distmaps = HashMap::new();
    for (&name, room) in rooms.iter() {
        distmaps.insert(name, dijkstra_mundane(&room.mundane));
    }

    let grid_size = rooms.values().next().unwrap().mundane.size().0 as i64;
    let mut subgrid_size = grid_size;
    for _ in 0..=8 {
        let mut next_distmaps = HashMap::new();
        for (&name, room) in rooms.iter() {
            next_distmaps.insert(
                name,
                dijkstra_recursive(&room.recursive, &distmaps, subgrid_size),
            );
        }

        distmaps = next_distmaps;
        subgrid_size *= grid_size;
    }

    let final_connections = &distmaps[&'T'];

    let answer = final_connections
        .iter()
        .filter(|(pos, _)| pos.x == 0)
        .flat_map(|(_, exits)| {
            exits
                .iter()
                .filter_map(|&(exit, dist)| (exit.x == subgrid_size - 1).then_some(dist))
        })
        .min()
        .unwrap();

    println!("{answer}");
}
