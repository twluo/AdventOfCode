use std::{error::Error, fs};

fn get_cost(input: &str) -> i32 {
    for cost in 1..input.len() {
        let mut token = vec!['?'; cost];
        for (i, c) in input.chars().enumerate() {
            let index = (i + 1) % cost;
            if token[index] == '?' {
                token[index] = c;
            } else if c != '?' && token[index] != c {
                break;
            }
            if i == input.len() - 1 {
                return cost as i32;
            }
        }
    }
    input.len() as i32
}

fn get_cost_no_mut_helper(
    input: &[u8],
    index: usize,
    step: usize,
    limit: usize,
    seen: char,
) -> bool {
    if index >= limit {
        return true;
    }
    if input[index] as char == '?' {
        return get_cost_no_mut_helper(input, index + step, step, limit, seen);
    }
    if seen != '?' && seen != input[index] as char {
        return false;
    }
    get_cost_no_mut_helper(input, index + step, step, limit, input[index] as char)
}

fn get_cost_no_mut(input: &[u8]) -> i32 {
    for cost in 1..input.len() {
        for token_pos in 0..cost {
            if !get_cost_no_mut_helper(input, token_pos, cost, input.len(), '?') {
                break;
            }
            if token_pos == cost - 1 {
                return cost as i32;
            }
        }
    }
    return input.len() as i32;
}

fn main() -> Result<(), Box<dyn Error>> {
    let contents = fs::read_to_string("day04.txt")?;

    let inputs: Vec<&str> = contents.lines().map(|line| line.trim()).collect();

    println!(
        "Part 1:{}",
        inputs.iter().map(|input| get_cost(input)).sum::<i32>()
    );
    println!("Part 2:{}", get_cost(&inputs.join("")));
    println!(
        "Part 1 no mut:{}",
        inputs
            .iter()
            .map(|input| get_cost_no_mut(input.as_bytes()))
            .sum::<i32>()
    );
    println!(
        "Part 2 no mut:{}",
        get_cost_no_mut(&inputs.join("").as_bytes())
    );
    Ok(())
}
