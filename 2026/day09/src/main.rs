use utils::{
    disjoint_set::DisjointSet,
    glam::{IVec2, ivec2},
    grid::{DenseGrid, OrthoDir},
    read_input_file,
};

const NORTH: u8 = 0b0001;
const SOUTH: u8 = 0b0010;
const EAST: u8 = 0b0100;
const WEST: u8 = 0b1000;

const WALL: u8 = 0;

const VERT: u8 = NORTH | SOUTH;
const HORI: u8 = EAST | WEST;
const F: u8 = EAST | SOUTH;
const SEVEN: u8 = WEST | SOUTH;
const L: u8 = EAST | NORTH;
const J: u8 = WEST | NORTH;

const TRACES: [u8; 6] = [VERT, HORI, F, SEVEN, L, J];

const fn flip(x: u8) -> u8 {
    let north = (x & SOUTH) >> 1;
    let south = (x & NORTH) << 1;
    let east = (x & WEST) >> 1;
    let west = (x & EAST) << 1;
    north | south | east | west
}

const fn dir_to_flag(dir: OrthoDir) -> u8 {
    match dir {
        OrthoDir::North => NORTH,
        OrthoDir::East => EAST,
        OrthoDir::South => SOUTH,
        OrthoDir::West => WEST,
    }
}

fn flag_to_dirs(flags: u8) -> Vec<OrthoDir> {
    let mut dirs = Vec::with_capacity(4);
    for dir in OrthoDir::ALL {
        if (flags & dir_to_flag(dir)) > 0 {
            dirs.push(dir);
        }
    }
    dirs
}

fn flags_to_char(flags: u8) -> char {
    match flags {
        WALL => '#',
        VERT => '│',
        HORI => '─',
        F => '╭',
        SEVEN => '╮',
        L => '╰',
        J => '╯',
        _ => '.',
    }
}

fn char_to_flags(c: char) -> Option<u8> {
    Some(match c {
        '#' => WALL,
        '|' | '│' => VERT,
        '-' | '─' => HORI,
        'F' | '╭' => F,
        '7' | '╮' => SEVEN,
        'L' | '╰' => L,
        'J' | '╯' => J,
        _ => return None,
    })
}

fn millis(x: u8) -> i64 {
    match x {
        VERT => 2,
        HORI => 3,
        F => 5,
        SEVEN => 7,
        L => 11,
        J => 13,
        _ => 0,
    }
}

fn parse(input: &str) -> DenseGrid<Option<u8>> {
    DenseGrid::read_from_str(input, |_, c| char_to_flags(c)).unwrap()
}

#[derive(Clone)]
struct DeductionGrid {
    grid: DenseGrid<Option<u8>>,
    disjoint_set: DisjointSet<IVec2>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum DeductionResult {
    NoChange,
    Change,
    Invalid,
}

impl DeductionGrid {
    fn new(before_grid: DenseGrid<Option<u8>>) -> Self {
        let disjoint_set = before_grid
            .items()
            .filter_map(|(pos, &val)| (val != Some(WALL)).then_some(pos))
            .collect();

        let grid = DenseGrid::new(before_grid.size(), |pos| {
            if before_grid[pos] == Some(WALL) {
                Some(WALL)
            } else {
                None
            }
        });

        let mut g = Self { grid, disjoint_set };

        for (pos, &val) in before_grid.items() {
            if let Some(t) = val
                && t != WALL
            {
                assert!(g.set(pos, t));
            }
        }

        g
    }

    fn set(&mut self, pos: IVec2, val: u8) -> bool {
        self.grid[pos] = Some(val);

        let sets_before = self.disjoint_set.sets();

        let mut link_count = 0;
        for dir in flag_to_dirs(val) {
            let neighbor = pos + dir.delta();
            if self.grid[neighbor].is_some() {
                self.disjoint_set.union(&pos, &neighbor);
                link_count += 1;
            }
        }

        let sets_after = self.disjoint_set.sets();

        sets_after + link_count == sets_before || sets_after == 1
    }

    fn possibilities_at(&self, pos: IVec2) -> Vec<u8> {
        if matches!(self.grid.get(pos), Some(None)) {
            let mut possibilities = TRACES.to_vec();

            for dir in OrthoDir::ALL {
                let dir_flag = dir_to_flag(dir);
                let neighbor = pos + dir.delta();
                let neighbor_val = match self.grid.get(neighbor) {
                    None => WALL,
                    Some(None) => continue,
                    Some(Some(t)) => *t,
                };

                possibilities.retain(|&t| (flip(neighbor_val) & dir_flag) == (t & dir_flag));
            }

            possibilities
        } else {
            Vec::new()
        }
    }

    fn simple_deduce_iteration(&mut self) -> DeductionResult {
        let mut changed = false;

        for pos in self.grid.coords() {
            if self.grid[pos].is_none() {
                let possibilities = self.possibilities_at(pos);
                if possibilities.is_empty() {
                    return DeductionResult::Invalid;
                } else if possibilities.len() == 1 {
                    if !self.set(pos, possibilities[0]) {
                        return DeductionResult::Invalid;
                    }
                    changed = true;
                }
            }
        }

        if changed {
            DeductionResult::Change
        } else {
            DeductionResult::NoChange
        }
    }

    fn simple_deduce(&mut self) -> bool {
        loop {
            match self.simple_deduce_iteration() {
                DeductionResult::NoChange => return true,
                DeductionResult::Change => (),
                DeductionResult::Invalid => return false,
            }
        }
    }

    fn print_time(&self) -> i64 {
        self.grid
            .items()
            .map(|(pos, val)| {
                let factor = 1 + pos.y + pos.x * 1000;
                let base = millis(val.unwrap_or(0));
                base * factor as i64
            })
            .sum()
    }

    #[allow(unused)]
    fn debug_print(&self) {
        for y in 0..self.grid.height() {
            for x in 0..self.grid.width() {
                print!(
                    "{}",
                    self.grid[ivec2(x, y)].map(flags_to_char).unwrap_or('.')
                );
            }
            println!();
        }
        println!();
    }

    fn backtracking_search(&self) -> Option<Self> {
        for pos in self.grid.coords() {
            if self.grid[pos].is_none() {
                let possibilities = self.possibilities_at(pos);

                if possibilities.is_empty() {
                    return None;
                }

                for possibility in possibilities {
                    let mut child = self.clone();
                    if !child.set(pos, possibility) {
                        continue;
                    }
                    if !child.simple_deduce() {
                        continue;
                    }

                    if let Some(result) = child.backtracking_search() {
                        return Some(result);
                    }
                }

                return None;
            }
        }

        Some(self.clone())
    }
}

fn main() {
    let input = read_input_file!();
    let grid = parse(&input);

    let mut grid = DeductionGrid::new(grid);

    assert!(grid.simple_deduce());
    // grid.debug_print();

    println!("{}", grid.print_time());

    let result = grid.backtracking_search().expect("unsolvable");
    // result.debug_print();
    println!("{}", result.print_time());
}
