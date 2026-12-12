use std::cmp::Ordering;

use utils::read_input_file;

#[derive(Debug, Clone, Copy)]
enum Operation {
    Add(i64),
    SubFrom(i64),
}

impl Operation {
    fn apply(self, acc: i64) -> i64 {
        match self {
            Operation::Add(x) => acc + x,
            Operation::SubFrom(x) => x - acc,
        }
    }

    fn apply_ranges(self, r: DensityRanges) -> DensityRanges {
        match self {
            Operation::Add(x) => r.offset(x as f64),
            Operation::SubFrom(x) => r.invert().offset(x as f64),
        }
    }
}

#[derive(Debug, Clone, Copy)]
enum Condition {
    GreaterThan(i64),
    LessThan(i64),
}

impl Condition {
    fn passes(self, acc: i64) -> bool {
        match self {
            Condition::GreaterThan(x) => acc > x,
            Condition::LessThan(x) => acc < x,
        }
    }

    fn split(self, r: DensityRanges) -> (DensityRanges, DensityRanges) {
        match self {
            Condition::GreaterThan(x) => {
                let (left, right) = r.split((x + 1) as f64);
                (left, right)
            }
            Condition::LessThan(x) => {
                let (left, right) = r.split(x as f64);
                (right, left)
            }
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct Instruction {
    op: Operation,
    cond: Option<Condition>,
}

impl Instruction {
    fn apply(self, acc: i64) -> i64 {
        if self.cond.map(|c| c.passes(acc)).unwrap_or(true) {
            self.op.apply(acc)
        } else {
            acc
        }
    }

    fn apply_ranges(self, r: DensityRanges) -> DensityRanges {
        if let Some(cond) = self.cond {
            let (passive, active) = cond.split(r);
            passive.merge(&self.op.apply_ranges(active))
        } else {
            self.op.apply_ranges(r)
        }
    }
}

fn parse_line(line: &str) -> Instruction {
    let tokens: Vec<_> = line.split_whitespace().collect();

    let op = match tokens[3] {
        "+" => Operation::Add(tokens[4].parse().unwrap()),
        "-" => Operation::SubFrom(tokens[2].parse().unwrap()),
        _ => unreachable!(),
    };

    let cond = match tokens.get(7).copied() {
        Some("<") => Some(Condition::LessThan(tokens[8].parse().unwrap())),
        Some(">") => Some(Condition::GreaterThan(tokens[8].parse().unwrap())),
        None => None,
        _ => unreachable!(),
    };

    Instruction { op, cond }
}

fn parse(input: &str) -> Vec<Instruction> {
    input.lines().map(parse_line).collect()
}

// This is kind of like an interval set, but not.
#[derive(Debug, Clone, PartialEq)]
struct DensityRanges {
    ranges: Vec<(f64, f64)>,
    density: Vec<i64>,
}

// Oh god this is horrible
impl DensityRanges {
    fn all() -> Self {
        Self {
            ranges: vec![(-f64::INFINITY, f64::INFINITY)],
            density: vec![1],
        }
    }

    fn fix(mut self) -> Self {
        if self.ranges.is_empty() {
            self.ranges.push((-f64::INFINITY, f64::INFINITY));
            self.density.push(0);
            return self;
        }

        if self.ranges[0].0 != -f64::INFINITY {
            self.ranges.insert(0, (-f64::INFINITY, self.ranges[0].0));
            self.density.insert(0, 0);
        }

        if self.ranges[self.ranges.len() - 1].1 != f64::INFINITY {
            self.ranges
                .push((self.ranges[self.ranges.len() - 1].1, f64::INFINITY));
            self.density.push(0);
        }

        self
    }

    fn simplify(mut self) -> Self {
        let mut result = Self {
            ranges: Vec::with_capacity(self.ranges.len()),
            density: Vec::with_capacity(self.ranges.len()),
        };

        for i in 0..self.ranges.len() {
            let (a, b) = self.ranges[i];
            if a != b {
                result.ranges.push((a, b));
                result.density.push(self.density[i]);
            }
        }

        self = result.fix();
        let mut result = Self {
            ranges: Vec::with_capacity(self.ranges.len()),
            density: Vec::with_capacity(self.ranges.len()),
        };
        result.ranges.push(self.ranges[0]);
        result.density.push(self.density[0]);
        for i in 1..self.ranges.len() {
            let (a, b) = self.ranges[i];
            if self.density[i] == *result.density.last().unwrap() {
                result.ranges.last_mut().unwrap().1 = b;
            } else {
                result.ranges.push((a, b));
                result.density.push(self.density[i]);
            }
        }

        result.fix()
    }

    fn offset(mut self, offset: f64) -> Self {
        self.ranges.iter_mut().for_each(|(a, b)| {
            *a += offset;
            *b += offset;
        });
        self
    }

    fn split(mut self, s: f64) -> (Self, Self) {
        match self.ranges.binary_search_by(|&(a, _)| {
            if a < s {
                Ordering::Less
            } else if a == s {
                Ordering::Equal
            } else {
                Ordering::Greater
            }
        }) {
            Err(0) => unreachable!("aa"),
            Err(n) if n > self.ranges.len() => unreachable!("bb {s} {self:?}"),
            Ok(i) => (
                Self {
                    ranges: self.ranges[..i].to_vec(),
                    density: self.density[..i].to_vec(),
                }
                .simplify(),
                Self {
                    ranges: self.ranges[i..].to_vec(),
                    density: self.density[i..].to_vec(),
                }
                .simplify(),
            ),
            Err(i) => {
                let (a, b) = self.ranges[i - 1];
                self.ranges[i - 1] = (a, s);
                self.ranges.insert(i, (s, b));
                self.density.insert(i, self.density[i - 1]);

                self.split(s)
            }
        }
    }

    fn invert(mut self) -> Self {
        self.ranges.reverse();
        for (a, b) in self.ranges.iter_mut() {
            std::mem::swap(b, a);
            *a = 1.0 - *a;
            *b = 1.0 - *b;
        }
        self.density.reverse();

        self
    }

    fn merge(&self, other: &Self) -> Self {
        let mut result = Self {
            ranges: Vec::new(),
            density: Vec::new(),
        };

        let mut i = 0;
        let mut j = 0;

        let mut curr = -f64::INFINITY;
        while i < self.ranges.len() && j < other.ranges.len() {
            let a = self.ranges[i].1;
            let b = other.ranges[j].1;

            result.density.push(self.density[i] + other.density[j]);

            if a <= b {
                i += 1;
                result.ranges.push((curr, a));
                curr = a;
            } else {
                j += 1;
                result.ranges.push((curr, b));
                curr = b;
            }
        }

        while i < self.ranges.len() {
            let a = self.ranges[i].1;
            result.ranges.push((curr, a));
            result.density.push(self.density[i]);
            curr = a;
            i += 1;
        }

        while j < other.ranges.len() {
            let b = other.ranges[j].1;
            result.ranges.push((curr, b));
            result.density.push(other.density[j]);
            curr = b;
            j += 1;
        }

        result.simplify()
    }

    fn density_at(&self, s: f64) -> i64 {
        let i = match self.ranges.binary_search_by(|&(a, _)| {
            if a < s {
                Ordering::Less
            } else if a == s {
                Ordering::Equal
            } else {
                Ordering::Greater
            }
        }) {
            Err(0) => unreachable!(),
            Err(n) if n > self.ranges.len() => unreachable!(),
            Err(i) => i - 1,
            Ok(i) => i,
        };
        self.density[i]
    }
}

fn star1(instrs: &[Instruction]) -> i64 {
    let mut acc = 2026;

    for i in instrs {
        acc = i.apply(acc);
    }

    acc
}

fn star2(instrs: &[Instruction]) -> i64 {
    let mut ranges = DensityRanges::all();

    for i in instrs {
        ranges = i.apply_ranges(ranges);
    }

    ranges.density_at(2026.0)
}

fn main() {
    let input = read_input_file!();
    let instrs = parse(&input);

    println!("{}", star1(&instrs));
    println!("{}", star2(&instrs));
}

#[cfg(test)]
mod test {
    use crate::DensityRanges;

    #[test]
    fn simplify_noop() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4],
        };

        assert_eq!(
            range.simplify(),
            DensityRanges {
                ranges: vec![
                    (-f64::INFINITY, -5.0),
                    (-5.0, 1.0),
                    (1.0, 3.0),
                    (3.0, f64::INFINITY),
                ],
                density: vec![1, 2, 3, 4],
            }
        );
    }

    #[test]
    fn simplify_merge_eq_density() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 2, 4],
        };

        assert_eq!(
            range.simplify(),
            DensityRanges {
                ranges: vec![(-f64::INFINITY, -5.0), (-5.0, 3.0), (3.0, f64::INFINITY),],
                density: vec![1, 2, 4],
            }
        );
    }
    #[test]
    fn simplify_merge_zeros() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -f64::INFINITY),
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 1.0),
                (1.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4, 5, 6, 7],
        };

        assert_eq!(
            range.simplify(),
            DensityRanges {
                ranges: vec![
                    (-f64::INFINITY, -5.0),
                    (-5.0, 1.0),
                    (1.0, 3.0),
                    (3.0, f64::INFINITY),
                ],
                density: vec![2, 3, 6, 7],
            }
        );
    }

    #[test]
    fn simplify_merge_into_nothing() {
        let range = DensityRanges {
            ranges: vec![(-f64::INFINITY, -0.0), (-0.0, 0.0), (0.0, f64::INFINITY)],
            density: vec![1, 5, 1],
        };

        assert_eq!(
            range.simplify(),
            DensityRanges {
                ranges: vec![(-f64::INFINITY, f64::INFINITY),],
                density: vec![1],
            }
        );
    }

    #[test]
    fn split_on_boundary() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4],
        };

        assert_eq!(
            range.split(1.0),
            (
                DensityRanges {
                    ranges: vec![(-f64::INFINITY, -5.0), (-5.0, 1.0), (1.0, f64::INFINITY),],
                    density: vec![1, 2, 0],
                },
                DensityRanges {
                    ranges: vec![(-f64::INFINITY, 1.0), (1.0, 3.0), (3.0, f64::INFINITY),],
                    density: vec![0, 3, 4],
                }
            )
        );
    }

    #[test]
    fn split_off_boundary() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4],
        };

        assert_eq!(
            range.split(2.0),
            (
                DensityRanges {
                    ranges: vec![
                        (-f64::INFINITY, -5.0),
                        (-5.0, 1.0),
                        (1.0, 2.0),
                        (2.0, f64::INFINITY),
                    ],
                    density: vec![1, 2, 3, 0],
                },
                DensityRanges {
                    ranges: vec![(-f64::INFINITY, 2.0), (2.0, 3.0), (3.0, f64::INFINITY),],
                    density: vec![0, 3, 4],
                }
            )
        );
    }

    #[test]
    fn invert() {
        let range = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4],
        };

        assert_eq!(
            range.invert(),
            DensityRanges {
                ranges: vec![
                    (-f64::INFINITY, -2.0),
                    (-2.0, 0.0),
                    (0.0, 6.0),
                    (6.0, f64::INFINITY),
                ],
                density: vec![4, 3, 2, 1],
            }
        );
    }

    #[test]
    fn merge() {
        let left = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -5.0),
                (-5.0, 1.0),
                (1.0, 3.0),
                (3.0, f64::INFINITY),
            ],
            density: vec![1, 2, 3, 4],
        };

        let right = DensityRanges {
            ranges: vec![
                (-f64::INFINITY, -7.0),
                (-7.0, 1.0),
                (1.0, 2.0),
                (2.0, f64::INFINITY),
            ],
            density: vec![100, 200, 300, 400],
        };

        let a = left.merge(&right);
        let b = right.merge(&left);

        assert_eq!(
            a,
            DensityRanges {
                ranges: vec![
                    (-f64::INFINITY, -7.0),
                    (-7.0, -5.0),
                    (-5.0, 1.0),
                    (1.0, 2.0),
                    (2.0, 3.0),
                    (3.0, f64::INFINITY)
                ],
                density: vec![101, 201, 202, 303, 403, 404]
            }
        );

        assert_eq!(a, b);
    }
}
