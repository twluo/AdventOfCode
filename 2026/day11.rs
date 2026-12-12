use std::ops::Range;
use std::time::{Instant, SystemTime, UNIX_EPOCH};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Operator {
    Add,
    Sub,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Comparitor {
    Greater,
    Lesser,
}

type Comparison = (Comparitor, i64);
type Operation = (Operator, i64);
type Instruction = (Option<Operation>, Option<Comparison>);

fn parse_operation(raw_operation: &str) -> Option<Operation> {
    if raw_operation.contains("+") {
        let (_, raw_value) = raw_operation.split_once(" + ")?;
        Some((Operator::Add, raw_value.parse().unwrap()))
    } else if raw_operation.contains("-") {
        let (raw_value, _) = raw_operation.split_once(" - ")?;
        Some((Operator::Sub, raw_value.parse().unwrap()))
    } else {
        None
    }
}

fn parse_comparison(raw_comparator: &str) -> Option<Comparison> {
    if raw_comparator.contains(">") {
        let (_, raw_value) = raw_comparator.split_once(" > ")?;
        Some((Comparitor::Greater, raw_value.parse().unwrap()))
    } else if raw_comparator.contains("<") {
        let (_, raw_value) = raw_comparator.split_once(" < ")?;
        Some((Comparitor::Lesser, raw_value.parse().unwrap()))
    } else {
        None
    }
}
fn parse_line(line: &str) -> Instruction {
    let (_, instruction) = line.split_once("= ").unwrap();
    if instruction.contains("if") {
        let (operation, comparison) = instruction.split_once(" if ").unwrap();
        (parse_operation(&operation), parse_comparison(&comparison))
    } else {
        (parse_operation(&instruction), None)
    }
}

fn evaluate_operation(acc: i64, operation: Option<Operation>) -> i64 {
    match operation {
        Some((Operator::Add, value)) => acc + value,
        Some((Operator::Sub, value)) => value - acc,
        _ => acc,
    }
}

fn evaluate_comparitor(acc: i64, comparitor: Option<Comparison>) -> bool {
    match comparitor {
        Some((Comparitor::Greater, value)) => acc > value,
        Some((Comparitor::Lesser, value)) => acc < value,
        _ => true,
    }
}

fn evaluate_instruction(acc: i64, (operation, comparitor): Instruction) -> i64 {
    if evaluate_comparitor(acc, comparitor) {
        evaluate_operation(acc, operation)
    } else {
        acc
    }
}

fn evaluate(acc: i64, instructions: Vec<Instruction>) -> i64 {
    instructions.into_iter().fold(acc, |new_acc, instruction| {
        evaluate_instruction(new_acc, instruction)
    })
}

fn inverse_evaluate_operation(target: &Range<i64>, operation: Option<Operation>) -> Range<i64> {
    match operation {
        Some((Operator::Add, value)) => (target.start - value)..(target.end - value),
        Some((Operator::Sub, value)) => (value - target.end + 1)..(value - target.start + 1),
        None => target.clone(),
    }
}

fn inverse_evaluate_instruction(
    target: Range<i64>,
    (operation, comparitor): Instruction,
) -> Vec<Range<i64>> {
    let acc = inverse_evaluate_operation(&target, operation);
    let (applied, skipped) = match comparitor {
        Some((Comparitor::Greater, value)) => {
            let split = value + 1;
            (
                acc.start.max(split)..acc.end,
                Some(target.start..target.end.min(split)),
            )
        }
        Some((Comparitor::Lesser, value)) => (
            acc.start..acc.end.min(value),
            Some(target.start.max(value)..target.end),
        ),
        None => (acc, None),
    };

    std::iter::once(applied)
        .chain(skipped)
        .filter(|range| !range.is_empty())
        .collect()
}

fn merge_ranges(ranges: &Vec<Range<i64>>) -> Vec<Range<i64>> {
    let (starts, ends): (
        std::collections::BinaryHeap<_>,
        std::collections::BinaryHeap<_>,
    ) = ranges
        .iter()
        .filter(|range| !range.is_empty())
        .map(|range| (range.start, range.end))
        .unzip();
    let endpoints: Vec<_> = starts
        .into_sorted_vec()
        .into_iter()
        .zip(ends.into_sorted_vec())
        .collect();
    endpoints
        .chunk_by(|left, right| left.1 >= right.0)
        .map(|chunk| chunk[0].0..chunk[chunk.len() - 1].1)
        .collect()
}

fn inverse_evaluate(targets: &Vec<Range<i64>>, instructions: Vec<Instruction>) -> usize {
    instructions
        .into_iter()
        .rev()
        .fold(merge_ranges(targets), |targets, instruction| {
            let previous: Vec<_> = targets
                .into_iter()
                .flat_map(|target| inverse_evaluate_instruction(target, instruction))
                .collect();
            merge_ranges(&previous)
        })
        .into_iter()
        .map(|range| range.end.abs_diff(range.start) as usize)
        .sum()
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string("day11.txt")?;
    let instructions = contents
        .lines()
        .map(|line| parse_line(&line))
        .collect::<Vec<_>>();
    let utc_time = || -> Result<String, std::time::SystemTimeError> {
        let seconds = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
        let (hours, minutes, seconds) = (seconds / 3600 % 24, seconds / 60 % 60, seconds % 60);
        Ok(format!("{hours:02}:{minutes:02}:{seconds:02} UTC"))
    };
    let started = Instant::now();
    println!("Part 1: {}", evaluate(2026, instructions.clone()));
    println!(
        "Part 1 finished: {} (elapsed: {:.2?})",
        utc_time().unwrap(),
        started.elapsed()
    );
    println!(
        "Part 2: {}",
        inverse_evaluate(&vec![2026..2027], instructions)
    );
    println!(
        "Part 2 finished: {} (elapsed: {:.2?})",
        utc_time().unwrap(),
        started.elapsed()
    );
    Ok(())
}
