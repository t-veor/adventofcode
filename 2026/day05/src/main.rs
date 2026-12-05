use std::{collections::HashSet, str::FromStr, sync::Arc};

use utils::read_input_file;

fn to_base(mut x: u32, base: u32) -> Vec<u32> {
    let mut result = Vec::new();

    while x > 0 {
        result.push(x % base);
        x /= base;
    }

    result.reverse();

    if result.is_empty() {
        result.push(0);
    }

    result
}

fn from_base(xs: &[u32], base: u32) -> u32 {
    let mut result = 0;
    for x in xs {
        result *= base;
        result += x;
    }
    result
}

#[derive(Debug, Clone, Copy)]
enum Button {
    Append(u8),
    Mul(u8),
    Div(u8),
    Replace(u8, u8),
    Oct,
    Bksp,
}

impl FromStr for Button {
    type Err = ();

    fn from_str(s: &str) -> Result<Self, Self::Err> {
        let bytes = s.as_bytes();
        // just some dirty ad-hoc parsing
        Ok(match bytes.get(1).ok_or(())? {
            c @ b'0'..=b'9' => {
                if bytes.get(2).ok_or(())? == &b'-' {
                    Button::Replace(c - b'0', bytes.get(4).ok_or(())? - b'0')
                } else {
                    Button::Append(c - b'0')
                }
            }
            b'*' => Button::Mul(bytes.get(2).ok_or(())? - b'0'),
            b'/' => Button::Div(bytes.get(2).ok_or(())? - b'0'),
            b'o' => Button::Oct,
            b'b' => Button::Bksp,
            _ => return Err(()),
        })
    }
}

impl Button {
    fn act(self, x: u32) -> u32 {
        match self {
            Button::Append(n) => x * 10 + n as u32,
            Button::Mul(n) => x * n as u32,
            Button::Div(n) => x / n as u32,
            Button::Replace(a, b) => {
                let (a, b) = (a as u32, b as u32);
                let mut xs = to_base(x, 10);
                for i in xs.iter_mut() {
                    if *i == a {
                        *i = b;
                    }
                }
                from_base(&xs, 10)
            }
            Button::Oct => from_base(&to_base(x, 8), 10),
            Button::Bksp => x / 10,
        }
    }
}

fn parse(input: &str) -> Vec<Button> {
    input
        .split_whitespace()
        .map(|i| i.parse().unwrap())
        .collect()
}

fn star1(buttons: &[Button]) -> u32 {
    let mut frontier = Vec::new();
    let mut next_frontier = Vec::new();
    let mut seen = HashSet::new();

    frontier.push(0);
    seen.insert(0);

    for _ in 0..3 {
        while let Some(x) = frontier.pop() {
            for b in buttons {
                let y = b.act(x);

                if seen.insert(y) {
                    next_frontier.push(y);
                }
            }
        }
        std::mem::swap(&mut frontier, &mut next_frontier);
    }

    seen.iter().sum()
}

fn star2(buttons: &[Button]) -> u32 {
    let mut frontier = Vec::new();
    let mut next_frontier = Vec::new();
    let mut seen = HashSet::new();

    frontier.push(0);
    seen.insert(0);

    while !frontier.is_empty() {
        while let Some(x) = frontier.pop() {
            for b in buttons {
                let y = b.act(x);

                if y >= 10000 {
                    continue;
                }

                if seen.insert(y) {
                    next_frontier.push(y);
                }
            }
        }

        std::mem::swap(&mut frontier, &mut next_frontier);
    }

    seen.iter().sum()
}

fn main() {
    let input = read_input_file!();
    let buttons = parse(&input);

    println!("{}", star1(&buttons));
    println!("{}", star2(&buttons));
}
