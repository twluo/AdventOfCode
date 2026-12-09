fn stupid_solve(seed: &str, start: i32, length: i32) -> String {
    let first = (start - 1) as usize;
    let end = first + length as usize;
    let (_, expanded) =
        std::iter::successors(Some((0_usize, seed.to_string())), |(step, curr_seed)| {
            if curr_seed.len() >= end {
                return None;
            }
            let step = *step;
            let addition: String = curr_seed[step..=2 * step].chars().rev().collect();
            Some((step + 1, curr_seed.to_string() + &addition))
        })
        .last()
        .unwrap();

    expanded[first..end].to_owned()
}

fn smart_solve(seed: &str, start: u64, length: u64) -> String {
    let seed = seed.as_bytes();
    let seed_len = seed.len() as u64;
    let first = u64::from(start - 1);

    (first..first + u64::from(length))
        .map(|password_index| {
            let seed_index = std::iter::successors(Some(password_index), |&index| {
                if index < seed_len {
                    return None;
                }
                let index_in_extension = index - seed_len;
                let source_step = ((8 * index_in_extension + 1).isqrt() - 1) / 2;
                let offset = index_in_extension - source_step * (source_step + 1) / 2;
                Some(2 * source_step - offset)
            })
            .last()
            .unwrap();
            char::from(seed[seed_index as usize])
        })
        .collect()
}
fn main() -> Result<(), Box<dyn std::error::Error>> {
    println!("Part 1: {}", stupid_solve("vfdshmpk", 1666, 16));
    println!(
        "Part 2: {}",
        smart_solve("vfdshmpk", 100000000000000 + 1666, 16)
    );
    Ok(())
}
