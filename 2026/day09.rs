use std::time::{Instant, SystemTime, UNIX_EPOCH};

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

fn _print_grid(grid: &Vec<Vec<u8>>) {
    for row in grid {
        for &cell in row {
            print!("{}", char::from(cell));
        }
        println!();
    }
}

fn get_next_coord((x, y): (usize, usize), direction: Directions) -> Option<(usize, usize)> {
    let (dx, dy) = match direction {
        Directions::Up => (0, -1),
        Directions::Down => (0, 1),
        Directions::Left => (-1, 0),
        Directions::Right => (1, 0),
    };
    Some((x.checked_add_signed(dx)?, y.checked_add_signed(dy)?))
}

fn get_connections(grid: &Vec<Vec<u8>>, source: (usize, usize)) -> [Connection; 4] {
    ALL_DIRECTIONS.map(|dir| get_connections_for_direction(grid, source, dir))
}

fn get_connections_for_direction(
    grid: &Vec<Vec<u8>>,
    (x, y): (usize, usize),
    direction: Directions,
) -> Connection {
    let connectors = match direction {
        Directions::Up => DOWN_CONNECTORS,
        Directions::Down => UP_CONNECTORS,
        Directions::Left => RIGHT_CONNECTORS,
        Directions::Right => LEFT_CONNECTORS,
    };
    let neighbor = get_next_coord((x, y), direction)
        .and_then(|(next_x, next_y)| grid.get(next_y)?.get(next_x))
        .copied();

    match neighbor {
        Some(b'.') => Connection::Possible,
        Some(tile) if connectors.contains(&tile) => Connection::Required,
        _ => Connection::Blocked,
    }
}

fn replace_in_grid(grid: &Vec<Vec<u8>>, target: (usize, usize), replacement: u8) -> Vec<Vec<u8>> {
    (0..grid.len())
        .map(|y| {
            (0..grid[y].len())
                .map(|x| {
                    if (x, y) == target {
                        replacement
                    } else {
                        grid[y][x]
                    }
                })
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>()
}

fn trace_directions(tile: u8) -> Option<[Directions; 2]> {
    use Directions::{Down, Left, Right, Up};

    match tile {
        b'|' => Some([Up, Down]),
        b'-' => Some([Left, Right]),
        b'F' => Some([Down, Right]),
        b'7' => Some([Down, Left]),
        b'L' => Some([Up, Right]),
        b'J' => Some([Up, Left]),
        _ => None,
    }
}

fn trace_shape(connections: [bool; 4]) -> u8 {
    match connections {
        [true, true, false, false] => b'|',
        [false, false, true, true] => b'-',
        [true, false, true, false] => b'J',
        [true, false, false, true] => b'L',
        [false, true, true, false] => b'7',
        [false, true, false, true] => b'F',
        _ => b'.',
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

    trace_shape(shape)
}

fn deduce_grid_once(grid: &Vec<Vec<u8>>) -> Vec<Vec<u8>> {
    (0..grid.len())
        .map(|y| {
            (0..grid[y].len())
                .map(|x| {
                    if grid[y][x] == b'.' {
                        deduce(get_connections(grid, (x, y)))
                    } else {
                        grid[y][x]
                    }
                })
                .collect()
        })
        .collect()
}

fn deduce_grid(grid: &Vec<Vec<u8>>) -> Vec<Vec<u8>> {
    std::iter::successors(Some(grid.clone()), |current| {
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

fn get_next(
    grid: &Vec<Vec<u8>>,
    current: (usize, usize),
    direction: Directions,
) -> Option<((usize, usize), Directions)> {
    use Directions::{Down, Left, Right, Up};

    let (x, y) = get_next_coord(current, direction)?;
    let [a, b] = trace_directions(*grid.get(y)?.get(x)?)?;
    let entry = match direction {
        Up => Down,
        Down => Up,
        Left => Right,
        Right => Left,
    };
    let exit = if entry == a {
        b
    } else if entry == b {
        a
    } else {
        return None;
    };
    Some(((x, y), exit))
}

fn trace_loop(
    grid: &Vec<Vec<u8>>,
    start: (usize, usize),
    direction: Directions,
    seen: &mut [Vec<bool>],
) -> Option<usize> {
    seen[start.1][start.0] = true;
    std::iter::successors(get_next(grid, start, direction), |&(current, exit)| {
        if current == start {
            None
        } else {
            get_next(grid, current, exit)
        }
    })
    .inspect(|&((x, y), _)| seen[y][x] = true)
    .enumerate()
    .last()
    .and_then(|(index, (end, _))| (end == start).then_some(index + 1))
}

fn has_invalid_circuit(grid: &Vec<Vec<u8>>) -> bool {
    let trace_count = grid.iter().flatten().filter(|&&tile| tile != b'#').count();
    if trace_count == 0 {
        return true;
    }

    let mut seen: Vec<_> = grid.iter().map(|row| vec![false; row.len()]).collect();
    for (y, row) in grid.iter().enumerate() {
        for (x, &tile) in row.iter().enumerate() {
            if seen[y][x] {
                continue;
            }
            let Some([first, second]) = trace_directions(tile) else {
                continue;
            };
            let start = (x, y);
            if let Some(length) = trace_loop(grid, start, first, &mut seen) {
                return length < trace_count;
            }
            trace_loop(grid, start, second, &mut seen);
        }
    }

    false
}

fn pick_next_tile(grid: &Vec<Vec<u8>>) -> Option<((usize, usize), Vec<u8>)> {
    let connectors = [
        UP_CONNECTORS,
        DOWN_CONNECTORS,
        LEFT_CONNECTORS,
        RIGHT_CONNECTORS,
    ];

    (0..grid.len())
        .flat_map(|y| {
            (0..grid[y].len())
                .flat_map(|x| {
                    if grid[y][x] == b'.' {
                        Some((x, y))
                    } else {
                        None
                    }
                })
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>()
        .into_iter()
        .map(|coord| {
            let connections = get_connections(grid, coord);
            let options = b"|-F7LJ"
                .iter()
                .copied()
                .filter(|shape| {
                    connections.iter().zip(&connectors).all(
                        |(connection, sides)| match connection {
                            Connection::Required => sides.contains(shape),
                            Connection::Blocked => !sides.contains(shape),
                            Connection::Possible => true,
                        },
                    )
                })
                .collect::<Vec<_>>();
            (coord, options)
        })
        .min_by_key(|(_, options)| options.len())
}

fn guess_deduce_and_filter(grid: &Vec<Vec<u8>>) -> Vec<Vec<Vec<u8>>> {
    let Some((coord, options)) = pick_next_tile(grid) else {
        return Vec::new();
    };

    options
        .into_iter()
        .map(|shape| deduce_grid(&replace_in_grid(grid, coord, shape)))
        .filter(|grid| !has_invalid_circuit(grid))
        .collect()
}

fn fill_grid_by_guessing(grid: &Vec<Vec<u8>>) -> Option<Vec<Vec<u8>>> {
    let result = std::iter::repeat(()).try_fold(vec![grid.clone()], |pending, ()| {
        let Some(board) = pending.last() else {
            return Err(None);
        };
        if !board.iter().any(|row| row.contains(&b'.')) {
            return Err(pending.into_iter().next_back());
        }

        let guesses = guess_deduce_and_filter(board);
        let remaining = pending.len() - 1;
        Ok(pending
            .into_iter()
            .take(remaining)
            .chain(guesses.into_iter().rev())
            .collect())
    });

    match result {
        Err(board) => board,
        Ok(_) => None,
    }
}

fn calculate_cost(grid: &Vec<Vec<u8>>) -> u64 {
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
    let utc_time = || -> Result<String, std::time::SystemTimeError> {
        let seconds = SystemTime::now().duration_since(UNIX_EPOCH)?.as_secs();
        let (hours, minutes, seconds) = (seconds / 3600 % 24, seconds / 60 % 60, seconds % 60);
        Ok(format!("{hours:02}:{minutes:02}:{seconds:02} UTC"))
    };
    let started = Instant::now();
    println!("Started: {}", utc_time()?);
    let evolved_grid = deduce_grid(&grid);
    //_print_grid(&evolved_grid);
    println!("Part 1: {}", calculate_cost(&evolved_grid));
    println!(
        "Part 1 finished: {} (elapsed: {:.2?})",
        utc_time()?,
        started.elapsed()
    );
    let full_grid = fill_grid_by_guessing(&evolved_grid).ok_or("no single-loop repair found")?;
    println!("Part 2: {}", calculate_cost(&full_grid));
    println!(
        "Part 2 finished: {} (elapsed: {:.2?})",
        utc_time()?,
        started.elapsed()
    );
    Ok(())
}
