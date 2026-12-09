use std::{
    collections::{HashMap, HashSet},
    str::FromStr,
    sync::LazyLock,
};

use regex::Regex;
use utils::{
    glam::{Vec2, vec2},
    linear_algebra::{EPSILON, gauss_jordan_elimination},
    read_input_file,
};

static AT_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^([A-Z]+) is at (\d+),(\d+)$").unwrap());
static FROM_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^([A-Z]+) is ([+-]\d+),([+-]\d+) from ([A-Z]+)$").unwrap());
static BETWEEN_REGEX: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"^([A-Z]+) is between ([A-Z]+) and ([A-Z]+)$").unwrap());

#[derive(Debug, Clone)]
enum Relation {
    At {
        loc: String,
        pos: Vec2,
    },
    From {
        loc: String,
        from: String,
        delta: Vec2,
    },
    Between {
        loc: String,
        fst: String,
        snd: String,
    },
}

impl FromStr for Relation {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        if let Some(m) = AT_REGEX.captures(s) {
            Ok(Self::At {
                loc: m.get(1).unwrap().as_str().to_string(),
                pos: vec2(
                    m.get(2).unwrap().as_str().parse().unwrap(),
                    m.get(3).unwrap().as_str().parse().unwrap(),
                ),
            })
        } else if let Some(m) = FROM_REGEX.captures(s) {
            Ok(Self::From {
                loc: m.get(1).unwrap().as_str().to_string(),
                from: m.get(4).unwrap().as_str().to_string(),
                delta: vec2(
                    m.get(2).unwrap().as_str().parse().unwrap(),
                    m.get(3).unwrap().as_str().parse().unwrap(),
                ),
            })
        } else if let Some(m) = BETWEEN_REGEX.captures(s) {
            Ok(Self::Between {
                loc: m.get(1).unwrap().as_str().to_string(),
                fst: m.get(2).unwrap().as_str().to_string(),
                snd: m.get(3).unwrap().as_str().to_string(),
            })
        } else {
            Err(())
        }
    }
}

fn parse(input: &str) -> Vec<Relation> {
    input.lines().map(|line| line.parse().unwrap()).collect()
}

impl Relation {
    fn refs(&self) -> Vec<String> {
        match self {
            Relation::At { loc, .. } => vec![loc.clone()],
            Relation::From { loc, from, .. } => vec![loc.clone(), from.clone()],
            Relation::Between { loc, fst, snd } => vec![loc.clone(), fst.clone(), snd.clone()],
        }
    }

    fn write_into_matrix(
        &self,
        row: &mut [f64],
        column_mapping: &HashMap<String, usize>,
        getter: impl Fn(Vec2) -> f32,
    ) {
        match self {
            Relation::At { loc, pos } => {
                row[column_mapping[loc]] = 1.0;
                *row.last_mut().unwrap() = getter(*pos) as f64;
            }
            Relation::From { loc, from, delta } => {
                row[column_mapping[loc]] = 1.0;
                row[column_mapping[from]] = -1.0;
                *row.last_mut().unwrap() = getter(*delta) as f64;
            }
            Relation::Between { loc, fst, snd } => {
                row[column_mapping[loc]] = 1.0;
                row[column_mapping[fst]] = -0.5;
                row[column_mapping[snd]] = -0.5;
            }
        }
    }
}

fn lookup(matrix: &[Vec<f64>], col: usize) -> f64 {
    matrix
        .iter()
        .filter(|row| (row[col] - 1.0).abs() < EPSILON)
        .map(|row| *row.last().unwrap())
        .next()
        .unwrap()
}

fn main() {
    let input = read_input_file!();
    let relations = parse(&input);
    let all_refs: HashSet<String> = relations.iter().flat_map(|r| r.refs()).collect();

    let mut column_mapping = HashMap::new();
    for r in all_refs {
        column_mapping.insert(r, column_mapping.len());
    }

    let rows = relations.len();
    let cols = column_mapping.len() + 1;

    let mut x_matrix = vec![vec![0.0; cols]; rows];
    let mut y_matrix = vec![vec![0.0; cols]; rows];
    for (r, rel) in relations.iter().enumerate() {
        rel.write_into_matrix(&mut x_matrix[r], &column_mapping, |v| v.x);
        rel.write_into_matrix(&mut y_matrix[r], &column_mapping, |v| v.y);
    }

    let x_matrix = gauss_jordan_elimination(x_matrix);
    let y_matrix = gauss_jordan_elimination(y_matrix);

    println!(
        "{},{}",
        lookup(&x_matrix, column_mapping["SHOVEL"]),
        lookup(&y_matrix, column_mapping["SHOVEL"])
    );
    println!(
        "{},{}",
        lookup(&x_matrix, column_mapping["X"]),
        lookup(&y_matrix, column_mapping["X"])
    );
}
