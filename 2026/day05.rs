use std::{collections::HashSet, error::Error, fs, iter::repeat};
type Instruction = (i32, i32, i32);
const APPEND: i32 = 0;
const MULT: i32 = 1;
const DIV: i32 = 2;
const CONVERT: i32 = 3;
const OCT: i32 = 4;
const BKSP: i32 = 5;

fn digit_to_char(x: i32) -> char {
    match x {
        0 => '0',
        1 => '1',
        2 => '2',
        3 => '3',
        4 => '4',
        5 => '5',
        6 => '6',
        7 => '7',
        8 => '8',
        9 => '9',
        _ => 'F',
    }
}

fn convert_oct(dec: i32, acc: &str) -> i32 {
    if dec < 8 {
        (dec.to_string() + acc).parse().unwrap()
    } else {
        convert_oct(dec / 8, &((dec % 8).to_string() + acc))
    }
}

fn parse_instruction(raw_instruction: &str) -> Instruction {
    let inner = &raw_instruction[1..raw_instruction.len() - 1];
    if inner == "oct" {
        (OCT, 0, 0)
    } else if inner == "bksp" {
        (BKSP, 0, 0)
    } else if &inner[0..1] == "*" {
        (MULT, inner[1..2].parse().unwrap(), 0)
    } else if &inner[0..1] == "/" {
        (DIV, inner[1..2].parse().unwrap(), 0)
    } else if inner.len() == 4 {
        (
            CONVERT,
            inner[0..1].parse().unwrap(),
            inner[3..4].parse().unwrap(),
        )
    } else {
        (APPEND, inner[0..1].parse().unwrap(), 0)
    }
}

fn eval(curr: i32, instruction: Instruction) -> i32 {
    match instruction {
        (OCT, _, _) => convert_oct(curr, ""),
        (BKSP, _, _) => curr / 10,
        (MULT, x, _) => curr * x,
        (DIV, x, _) => curr / x,
        (APPEND, x, _) => curr * 10 + x,
        (CONVERT, x, y) => curr
            .to_string()
            .chars()
            .map(|num| {
                if num == digit_to_char(x) {
                    digit_to_char(y)
                } else {
                    num
                }
            })
            .collect::<String>()
            .parse()
            .unwrap(),
        _ => 0,
    }
}

fn traverse_1(
    current: i32,
    presses_left: usize,
    instructions: &[Instruction],
    found_numbers: &mut HashSet<i32>,
) {
    found_numbers.insert(current);
    if presses_left == 0 {
        return;
    }

    for &instruction in instructions {
        traverse_1(
            eval(current, instruction),
            presses_left - 1,
            instructions,
            found_numbers,
        );
    }
}

fn traverse_2(current: i32, instructions: &[Instruction], found_numbers: &mut HashSet<i32>) {
    if found_numbers.contains(&current) || current > 9999 {
        return;
    }
    found_numbers.insert(current);

    for &instruction in instructions {
        traverse_2(eval(current, instruction), instructions, found_numbers);
    }
}

fn solve_1(instructions: &[Instruction]) -> i32 {
    (0..3)
        .fold(
            (HashSet::new(), HashSet::from([0])),
            |(found, candidates), _| {
                let next: HashSet<i32> = candidates
                    .iter()
                    .flat_map(|&curr| {
                        instructions
                            .iter()
                            .map(move |&instruction| eval(curr, instruction))
                    })
                    .collect();
                (
                    found.into_iter().chain(next.iter().copied()).collect(),
                    next,
                )
            },
        )
        .0
        .iter()
        .sum::<i32>()
}

fn solve_2(instructions: &[Instruction]) -> i32 {
    let result = repeat(()).try_fold(
        (HashSet::new(), HashSet::from([0])),
        |(found, candidates), _| {
            let next: HashSet<i32> = candidates
                .iter()
                .flat_map(|&curr| {
                    instructions
                        .iter()
                        .map(move |&instruction| eval(curr, instruction))
                })
                .filter(|value| *value <= 9999 && !found.contains(value))
                .collect();

            if next.is_empty() {
                Err(found)
            } else {
                let found = found.into_iter().chain(next.iter().copied()).collect();
                Ok((found, next))
            }
        },
    );

    match result {
        Err(found) => found.into_iter().sum(),
        Ok(_) => 0,
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    let contents = fs::read_to_string("day05.txt")?;

    let instructions: Vec<Instruction> =
        contents.split_whitespace().map(parse_instruction).collect();
    let found_numbers_1: &mut HashSet<i32> = &mut HashSet::new();
    traverse_1(0, 3, &instructions, found_numbers_1);
    println!("Part 1: {}", found_numbers_1.iter().sum::<i32>());
    let found_numbers_2: &mut HashSet<i32> = &mut HashSet::new();
    traverse_2(0, &instructions, found_numbers_2);
    println!("Part 2: {}", found_numbers_2.iter().sum::<i32>());

    println!("Part 1: {}", solve_1(&instructions));
    println!("Part 2: {}", solve_2(&instructions));
    Ok(())
}
