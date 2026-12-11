use std::cmp::Reverse;
use std::collections::{BinaryHeap, HashMap, HashSet};
use std::time::{Instant, SystemTime, UNIX_EPOCH};

type Point = (usize, usize);

const OFFSETS: [(isize, isize); 4] = [(-1, 0), (1, 0), (0, -1), (0, 1)];

fn _print_region(region: &Vec<Vec<u8>>) {
    for row in region {
        for &cell in row {
            print!("{}", char::from(cell));
        }
        println!();
    }
}

fn parse_regions(contents: &str) -> Vec<Vec<Vec<u8>>> {
    let lines: Vec<_> = contents.lines().collect();

    lines
        .split(|line| line.trim().is_empty())
        .filter(|region| !region.is_empty())
        .map(|region| region.iter().map(|row| row.as_bytes().to_vec()).collect())
        .collect()
}

fn get_points_of_interest(region: &Vec<Vec<u8>>, point: u8) -> Vec<Point> {
    (0..region.len())
        .flat_map(|y| {
            (0..region[y].len()).filter_map(move |x| (region[y][x] == point).then_some((x, y)))
        })
        .collect::<Vec<_>>()
}

fn get_neighbors(region: &[Vec<u8>], (x, y): Point, seen: &HashSet<Point>) -> Vec<Point> {
    OFFSETS
        .iter()
        .filter_map(|&(dx, dy)| {
            let nx = x.checked_add_signed(dx)?;
            let ny = y.checked_add_signed(dy)?;
            let cell = *region.get(ny)?.get(nx)?;
            let neighbor = (nx, ny);
            (cell != b'#' && !seen.contains(&neighbor)).then_some(neighbor)
        })
        .collect()
}

fn steps_to_shelter(region: &Vec<Vec<u8>>, start: Point) -> i64 {
    let path_length = std::iter::successors(
        Some((HashSet::from([start]), HashSet::from([start]))),
        |(candidates, seen)| {
            if candidates.iter().any(|&(x, y)| region[y][x] == b'S') {
                return None;
            }
            let next: HashSet<Point> = candidates
                .iter()
                .flat_map(|&curr| get_neighbors(region, curr, seen))
                .filter(|candidate| !seen.contains(candidate))
                .collect();
            if next.is_empty() {
                None
            } else {
                let seen = seen.union(&next).copied().collect();
                Some((next, seen))
            }
        },
    )
    .map(|(candidates, _)| candidates)
    .collect::<Vec<_>>()
    .len() as i64;
    path_length - 1
}

fn steps_for_region(region: &Vec<Vec<u8>>) -> i64 {
    get_points_of_interest(&region, b'@')
        .into_iter()
        .map(|start| steps_to_shelter(&region, start))
        .fold(0, |left, right| left + right)
}

fn get_neighbors_simul(region: &[Vec<u8>], currs: &[Point]) -> Vec<Vec<Point>> {
    let try_move = |(x, y): Point, (dx, dy)| {
        let nx = x.checked_add_signed(dx)?;
        let ny = y.checked_add_signed(dy)?;
        let cell = *region.get(ny)?.get(nx)?;
        (cell != b'#').then_some((nx, ny))
    };
    OFFSETS
        .iter()
        .map(|&offset| {
            currs
                .iter()
                .map(|&curr| try_move(curr, offset).unwrap_or(curr))
                .collect::<Vec<_>>()
        })
        .collect()
}

fn steps_from_shelter(region: &Vec<Vec<u8>>) -> HashMap<Point, i32> {
    let shelters: HashSet<Point> = get_points_of_interest(region, b'S').into_iter().collect();
    std::iter::successors(Some((shelters.clone(), shelters)), |(candidates, seen)| {
        let next: HashSet<Point> = candidates
            .iter()
            .flat_map(|&curr| get_neighbors(region, curr, seen))
            .collect();
        if next.is_empty() {
            None
        } else {
            let seen = seen.union(&next).copied().collect();
            Some((next, seen))
        }
    })
    .zip(0..)
    .flat_map(|((candidates, _), steps)| candidates.into_iter().map(move |point| (point, steps)))
    .collect()
}

fn get_estimated_cost(points: &[Point], cost_map: &HashMap<Point, i32>) -> i32 {
    points.iter().fold(0, |estimate, point| {
        cost_map.get(point).map(|&cost| estimate.max(cost)).unwrap()
    })
}

fn steps_to_shelter_simul(region: &Vec<Vec<u8>>) -> i64 {
    let starts = get_points_of_interest(region, b'@');
    let cost_map = steps_from_shelter(region);
    let estimate = i64::from(get_estimated_cost(&starts, &cost_map));
    let mut best_steps = HashMap::from([(starts.clone(), 0)]);
    let mut frontier = BinaryHeap::from([(Reverse(estimate), 0, starts)]);

    while let Some((Reverse(total_estimate), steps, points)) = frontier.pop() {
        if best_steps.get(&points) != Some(&steps) {
            continue;
        }
        if total_estimate == steps {
            return steps;
        }

        let next_steps = steps + 1;
        for next in get_neighbors_simul(region, &points) {
            if best_steps
                .get(&next)
                .is_some_and(|&best| best <= next_steps)
            {
                continue;
            }
            let remaining = i64::from(get_estimated_cost(&next, &cost_map));
            best_steps.insert(next.clone(), next_steps);
            frontier.push((Reverse(next_steps + remaining), next_steps, next));
        }
    }
    -1
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string("day10.txt")?;
    let regions = parse_regions(&contents);
    let utc_time = || -> Result<String, std::time::SystemTimeError> {
        let seconds = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
        let (hours, minutes, seconds) = (seconds / 3600 % 24, seconds / 60 % 60, seconds % 60);
        Ok(format!("{hours:02}:{minutes:02}:{seconds:02} UTC"))
    };
    let started = Instant::now();
    println!("Started: {}", utc_time()?);
    println!(
        "Part 1: {}",
        regions
            .clone()
            .into_iter()
            .enumerate()
            .map(|(index, region)| {
                let answer = steps_for_region(&region);
                println!(
                    "Part 1 Region {index} finished: {} (elapsed: {:.2?})",
                    utc_time().unwrap(),
                    started.elapsed()
                );
                answer
            })
            .fold(1, |left, right| left * right)
    );
    println!(
        "Part 1 finished: {} (elapsed: {:.2?})",
        utc_time()?,
        started.elapsed()
    );
    println!(
        "Part 2: {}",
        regions
            .into_iter()
            .enumerate()
            .map(|(index, region)| {
                let answer = steps_to_shelter_simul(&region);
                println!(
                    "Part 2 Region {index} finished: {} (elapsed: {:.2?})",
                    utc_time().unwrap(),
                    started.elapsed()
                );
                answer
            })
            .fold(1, |left, right| left * right)
    );
    println!(
        "Part 2 finished: {} (elapsed: {:.2?})",
        utc_time()?,
        started.elapsed()
    );
    Ok(())
}
