use std::{cmp, collections::HashSet, error::Error, fs};

fn get_number_of_straight_squares(map: &[Vec<char>]) -> i32 {
    let mut count: i32 = 0;
    for y in 0..map.len() {
        for x in 0..map[y].len() {
            let curr = map[y][x];
            if curr == '#' {
                for offset in 1..(cmp::min(map.len() - y, map[y].len() - x)) {
                    if (map[y + offset][x] == '#')
                        && (map[y][x + offset] == '#')
                        && (map[y + offset][x + offset] == '#')
                    {
                        count += 1
                    }
                }
            }
        }
    }
    count
}

fn get_points(map: &[Vec<char>]) -> HashSet<(isize, isize)> {
    let mut points = HashSet::new();
    for y in 0..map.len() {
        for x in 0..map[y].len() {
            if map[y][x] == '#' {
                points.insert((x as isize, y as isize));
            }
        }
    }
    points
}

fn get_all_squares(map: &[Vec<char>]) -> i32 {
    let points = get_points(&map);
    let mut count = 0;
    for &(x, y) in &points {
        for &(right_x, right_y) in &points {
            let dx = right_x - x;
            let dy = right_y - y;
            if dx < 0 || dy <= 0 {
                continue;
            }
            if points.contains(&(x - dy, y + dx)) && points.contains(&(right_x - dy, right_y + dx))
            {
                count += 1;
            }
        }
    }
    count
}

fn main() -> Result<(), Box<dyn Error>> {
    let contents = fs::read_to_string("day03.txt")?;

    let map: Vec<Vec<char>> = contents
        .lines()
        .map(|line| line.trim().chars().collect())
        .collect();
    println!("Part 1:{}", get_number_of_straight_squares(&map));
    println!("Part 2:{}", get_all_squares(&map));
    Ok(())
}
