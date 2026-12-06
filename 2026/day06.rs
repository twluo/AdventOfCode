use std::collections::{HashMap, HashSet};
use std::iter::successors;

fn parse_row(row: &str) -> HashMap<&str, Vec<&str>> {
    let (parent, children) = row.split_once('-').unwrap();
    let children: Vec<&str> = children.split(',').collect();
    let parent_entry = HashMap::from([(parent, children.clone())]);
    let child_entry: HashMap<&str, Vec<&str>> = children
        .into_iter()
        .map(|child| HashMap::from([(child, vec![parent])]))
        .fold(parent_entry, |acc, child| {
            acc.into_iter().chain(child).collect()
        });
    child_entry
}

fn get_paths(contents: &str) -> HashMap<&str, Vec<&str>> {
    contents
        .lines()
        .map(parse_row)
        .reduce(|left, right| {
            let keys = left
                .keys()
                .copied()
                .chain(right.keys().copied().filter(|&key| !left.contains_key(key)));
            keys.map(|key| {
                let values = left
                    .get(key)
                    .into_iter()
                    .chain(right.get(key))
                    .flatten()
                    .copied()
                    .collect();
                (key, values)
            })
            .collect()
        })
        .unwrap_or(HashMap::new())
}

fn get_corners<'a>(paths: &HashMap<&'a str, Vec<&str>>) -> Vec<&'a str> {
    paths
        .iter()
        .filter_map(|(&key, neighbors)| (neighbors.len() == 2).then_some(key))
        .collect()
}

fn get_layers<'a>(paths: &HashMap<&'a str, Vec<&'a str>>, start: &'a str) -> Vec<HashSet<&'a str>> {
    successors(
        Some((HashSet::from([start]), HashSet::from([start]))),
        |(candidates, seen)| {
            let next: HashSet<&str> = candidates
                .iter()
                .flat_map(|&curr| paths.get(curr).into_iter().flatten().copied())
                .filter(|&candidate| !seen.contains(candidate))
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
    .collect()
}

fn get_center<'a>(paths: &'a HashMap<&'a str, Vec<&'a str>>) -> &'a str {
    get_corners(&paths)
        .into_iter()
        .map(|corner| get_layers(&paths, &corner))
        .map(|levels| levels[levels.len() / 2 as usize].clone())
        .reduce(|left, right| left.intersection(&right).copied().collect())
        .and_then(|intersection| intersection.into_iter().next())
        .unwrap()
}

fn get_distance(paths: &HashMap<&str, Vec<&str>>, start: &str, destination: &str) -> i32 {
    successors(
        Some((HashSet::from([start]), HashSet::from([start]))),
        |(candidates, seen)| {
            let next: HashSet<&str> = candidates
                .iter()
                .flat_map(|&curr| paths.get(curr).into_iter().flatten().copied())
                .filter(|&candidate| !seen.contains(candidate))
                .collect();
            if next.contains(destination) {
                None
            } else {
                let seen = seen.union(&next).copied().collect();
                Some((next, seen))
            }
        },
    )
    .collect::<Vec<_>>()
    .len() as i32
}

fn get_border((x, y): (i32, i32), distance: i32) -> HashSet<(i32, i32)> {
    (-distance..=distance)
        .flat_map(|dx| {
            let dy = distance - dx.abs();
            [(x + dx, y + dy), (x + dx, y - dy)]
        })
        .collect()
}

fn get_coordinate<'a>(
    paths: &'a HashMap<&'a str, Vec<&'a str>>,
    target: &'a str,
    references: Vec<(&'a str, (i32, i32))>,
) -> (i32, i32) {
    references
        .into_iter()
        .map(|(node, coord)| get_border(coord, get_distance(&paths, node, target)))
        .reduce(|left, right| left.intersection(&right).copied().collect())
        .unwrap()
        .into_iter()
        .next()
        .unwrap()
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string("day06.txt")?;
    let paths: HashMap<&str, Vec<&str>> = get_paths(&contents);
    println!("Part 1: {}", get_center(&paths));
    println!(
        "Part 2: {:?}",
        get_coordinate(
            &paths,
            "2026",
            vec![("1", (47, 30)), ("2", (29, 59)), ("3", (56, 35))]
        )
    );
    Ok(())
}
