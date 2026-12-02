use std::{cmp::Reverse, collections::HashMap, error::Error, fs};

fn count_instances(numbers: &[i32]) -> Vec<(i32, usize)> {
    let mut counts = HashMap::new();
    for &number in numbers {
        *counts.entry(number).or_insert(0) += 1;
    }

    let popularity: Vec<_> = counts.into_iter().collect();
    popularity
}

fn top_three(mut popularity: Vec<(i32, usize)>) -> Vec<(i32, usize)> {
    popularity.sort_unstable_by_key(|&(number, count)| (Reverse(count), number));
    popularity.truncate(3);
    popularity
}

fn bot_three(mut popularity: Vec<(i32, usize)>) -> Vec<(i32, usize)> {
    popularity.sort_unstable_by_key(|&(number, count)| (count, number));
    popularity.truncate(3);
    popularity
}

fn main() -> Result<(), Box<dyn Error>> {
    let contents = fs::read_to_string("day01.txt")?;

    let numbers: Vec<i32> = contents
        .lines()
        .map(|line| line.trim().parse::<i32>())
        .collect::<Result<Vec<_>, _>>()?;
    let popularity: Vec<(i32, usize)> = count_instances(&numbers);
    let mut answer1: i32 = 1;
    for (number, _) in top_three(popularity.clone()) {
        answer1 *= number
    }
    println!("Part 1: {}", answer1);
    let mut answer2: i32 = 1;
    for (number, _) in bot_three(popularity.clone()) {
        answer2 *= number
    }
    println!("Part 2: {}", answer2);
    Ok(())
}
