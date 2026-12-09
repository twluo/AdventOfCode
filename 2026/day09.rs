#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Directions {
    Up,
    Down,
    Left,
    Right,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Connection {
    Blocked,
    Possible,
    Required,
}
const ALL_DIRECTIONS: [Directions; 4] = [
    Directions::Up,
    Directions::Down,
    Directions::Left,
    Directions::Right,
];

const UP_CONNECTORS: [u8; 3] = [b'|', b'L', b'J'];
const DOWN_CONNECTORS: [u8; 3] = [b'|', b'F', b'7'];
const LEFT_CONNECTORS: [u8; 3] = [b'-', b'J', b'7'];
const RIGHT_CONNECTORS: [u8; 3] = [b'-', b'L', b'F'];

fn parse_grid(contents: &str) -> Vec<Vec<u8>> {
    contents.lines().map(|s| s.as_bytes().to_vec()).collect()
}

fn print_grid(grid: &[Vec<u8>]) {
    for row in grid {
        for &cell in row {
            print!("{}", char::from(cell));
        }
        println!();
    }
}
fn can_connect(grid: &[Vec<u8>], source: (usize, usize)) -> [Connection; 4] {
    ALL_DIRECTIONS.map(|dir| can_connect_direction(grid, source, dir))
}

fn can_connect_direction(
    grid: &[Vec<u8>],
    (x, y): (usize, usize),
    direction: Directions,
) -> Connection {
    let (dx, dy, connectors) = match direction {
        Directions::Up => (0, -1, DOWN_CONNECTORS),
        Directions::Down => (0, 1, UP_CONNECTORS),
        Directions::Left => (-1, 0, RIGHT_CONNECTORS),
        Directions::Right => (1, 0, LEFT_CONNECTORS),
    };
    let neighbor = x
        .checked_add_signed(dx)
        .zip(y.checked_add_signed(dy))
        .and_then(|(x, y)| grid.get(y)?.get(x))
        .copied();

    match neighbor {
        Some(b'.') => Connection::Possible,
        Some(tile) if connectors.contains(&tile) => Connection::Required,
        _ => Connection::Blocked,
    }
}

fn deduce(connections: [Connection; 4]) -> u8 {
    let required = connections.map(|connection| connection == Connection::Required);
    let allowed = connections.map(|connection| connection != Connection::Blocked);
    let shape = if required.iter().filter(|&&connected| connected).count() == 2 {
        required
    } else if allowed.iter().filter(|&&connected| connected).count() == 2 {
        allowed
    } else {
        return b'.';
    };

    match shape {
        [true, true, false, false] => b'|',
        [false, false, true, true] => b'-',
        [true, false, true, false] => b'J',
        [true, false, false, true] => b'L',
        [false, true, true, false] => b'7',
        [false, true, false, true] => b'F',
        _ => b'.',
    }
}

fn deduce_grid_once(grid: &[Vec<u8>]) -> Vec<Vec<u8>> {
    (0..grid.len())
        .map(|y| {
            (0..grid[y].len())
                .map(|x| {
                    if grid[y][x] == b'.' {
                        deduce(can_connect(grid, (x, y)))
                    } else {
                        grid[y][x]
                    }
                })
                .collect()
        })
        .collect()
}

fn deduce_grid(grid: Vec<Vec<u8>>) -> Vec<Vec<u8>> {
    std::iter::successors(Some(grid), |current| {
        let next = deduce_grid_once(current);
        if next == *current {
            None
        } else {
            Some(next)
        }
    })
    .last()
    .unwrap()
}

fn calculate_cost(grid: &[Vec<u8>]) -> u64 {
    (0..grid.len())
        .map(|y| {
            (0..grid[y].len())
                .map(|x| {
                    let scaling_factor = 1 + y as u64 + 1000 * x as u64;
                    match grid[y][x] {
                        b'|' => 2 * scaling_factor,
                        b'-' => 3 * scaling_factor,
                        b'F' => 5 * scaling_factor,
                        b'7' => 7 * scaling_factor,
                        b'L' => 11 * scaling_factor,
                        b'J' => 13 * scaling_factor,
                        _ => 0,
                    }
                })
                .fold(0, |left, right| left + right)
        })
        .fold(0, |left, right| left + right)
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string("day09.txt")?;
    let grid: Vec<Vec<u8>> = parse_grid(&contents);
    let evolved_grid = deduce_grid(grid);
    println!("Part 1: {}", calculate_cost(&evolved_grid));
    Ok(())
}
