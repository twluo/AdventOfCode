use std::{error::Error, fs};

fn get_value(loc: char) -> i32 {
    match loc {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => 0,
    }
}
fn calc_step(loc: char, destination: char) -> i32 {
    if loc == destination {
        6
    } else {
        (((get_value(destination) - get_value(loc)) % 6) + 6) % 6
    }
}

fn step_number(loc: char, instruction: &str, acc: i32) -> i32 {
    let mut chars = instruction.chars();

    match chars.next() {
        Some(first) => step_number(first, chars.as_str(), acc + calc_step(loc, first)),
        None => acc,
    }
}

fn count_instances(instructions: &str) -> [i32; 6] {
    let mut counts: [i32; 6] = [0; 6];
    for c in instructions.chars() {
        let addrs = get_value(c) as usize;
        counts[addrs] += 1;
    }
    counts
}

fn max_steps(loc: i32, mut instances: [i32; 6], acc: i32) -> i32 {
    let mut remaining: i32 = 0;
    for x in &instances {
        remaining += x
    }
    if remaining == 0 {
        acc
    } else {
        let mut new_loc = loc - 1;
        while new_loc != loc {
            if new_loc == -1 {
                new_loc = 5
            }
            if instances[new_loc as usize] != 0 {
                let steps = instances[loc as usize] * 6 + ((((new_loc - loc) % 6) + 6) % 6 as i32);
                instances[loc as usize] = 0;
                instances[new_loc as usize] -= 1;
                return max_steps(new_loc, instances, acc + steps);
            }
            new_loc -= 1
        }
        acc + instances[loc as usize] * 6
    }
}
fn main() -> Result<(), Box<dyn Error>> {
    let instructions = fs::read_to_string("day02.txt")?;
    println!("Part 1: {}", step_number('r', &instructions.trim(), 0));
    println!(
        "Part 2: {}",
        max_steps(0, count_instances(&instructions.trim()), 0)
    );
    Ok(())
}
