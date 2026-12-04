use utils::read_input_file;

fn to_ints(s: &str) -> Vec<i8> {
    s.chars()
        .map(|c| match c {
            'r' => 0,
            'o' => 1,
            'y' => 2,
            'g' => 3,
            'b' => 4,
            'v' => 5,
            '?' => -1,
            _ => unreachable!("unexpected char {c}"),
        })
        .collect()
}

fn min_instrs(s: &[u8]) -> usize {
    'outer: for instr_count in 1..s.len() {
        let mut table = vec![None; instr_count];

        for (i, &c) in s.iter().enumerate() {
            if c == b'?' {
                continue;
            }

            if let Some(d) = table[i % instr_count]
                && c != d
            {
                continue 'outer;
            }

            table[i % instr_count] = Some(c);
        }

        return instr_count;
    }

    s.len()
}

fn star1(input: &str) -> usize {
    input.lines().map(|line| min_instrs(line.as_bytes())).sum()
}

fn star2(input: &str) -> usize {
    let mut input = input.as_bytes().to_vec();
    input.retain(|&c| c != b'\n');
    min_instrs(&input)
}

fn main() {
    let input = read_input_file!();

    println!("{}", star1(&input));
    println!("{}", star2(&input));
}
