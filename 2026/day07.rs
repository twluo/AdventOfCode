use std::collections::{BTreeSet, HashMap, HashSet};

#[derive(Debug, Clone)]
struct Instruction {
    source: String,
    instruction_type: String,
    offset: Option<(i32, i32, String)>,
    at: Option<(i32, i32)>,
    between: Option<(String, String, String)>,
}

impl Instruction {
    fn parse_coord(raw_coords: &str) -> (i32, i32) {
        let (raw_x, raw_y) = raw_coords.trim().split_once(",").unwrap();
        (raw_x.parse().unwrap(), raw_y.parse().unwrap())
    }

    fn parse(raw_instruction: &str) -> HashMap<&str, Instruction> {
        let (location, remainder) = raw_instruction.split_once("is").unwrap();
        if remainder.contains("from") {
            let (offset, source) = remainder.split_once("from").unwrap();
            let (x, y) = Instruction::parse_coord(offset);
            let instruction = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("OFFSET"),
                offset: Some((x, y, source.trim().to_string())),
                at: None,
                between: None,
            };
            HashMap::from([(location.trim(), instruction)])
        } else if remainder.contains("at") {
            let (_, at) = remainder.split_once("at").unwrap();
            let instruction = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("AT"),
                offset: None,
                at: Some(Instruction::parse_coord(at)),
                between: None,
            };
            HashMap::from([(location.trim(), instruction)])
        } else if remainder.contains("between") {
            let (_, edges) = remainder.split_once("between").unwrap();
            let (a, b) = edges.split_once("and").unwrap();
            let instruction = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("BETWEEN"),
                offset: None,
                at: None,
                between: Some((
                    a.trim().to_string(),
                    location.trim().to_string(),
                    b.trim().to_string(),
                )),
            };
            HashMap::from([(location.trim(), instruction)])
        } else {
            HashMap::new()
        }
    }

    fn parse_on_steroids(raw_instruction: &str) -> HashMap<&str, Vec<Instruction>> {
        let (location, remainder) = raw_instruction.split_once("is").unwrap();
        if remainder.contains("from") {
            let (offset, source) = remainder.split_once("from").unwrap();
            let (x, y) = Instruction::parse_coord(offset);
            let instruction = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("OFFSET"),
                offset: Some((x, y, source.trim().to_string())),
                at: None,
                between: None,
            };
            let inverse_instruction = Instruction {
                source: source.trim().to_string(),
                instruction_type: String::from("OFFSET"),
                offset: Some((-x, -y, location.trim().to_string())),
                at: None,
                between: None,
            };
            HashMap::from([
                (location.trim(), vec![instruction]),
                (source.trim(), vec![inverse_instruction]),
            ])
        } else if remainder.contains("at") {
            let (_, at) = remainder.split_once("at").unwrap();
            let instruction = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("AT"),
                offset: None,
                at: Some(Instruction::parse_coord(at)),
                between: None,
            };
            HashMap::from([(location.trim(), vec![instruction])])
        } else if remainder.contains("between") {
            let (_, edges) = remainder.split_once("between").unwrap();
            let (a, b) = edges.split_once("and").unwrap();
            let instruction_loc = Instruction {
                source: location.trim().to_string(),
                instruction_type: String::from("BETWEEN"),
                offset: None,
                at: None,
                between: Some((
                    a.trim().to_string(),
                    location.trim().to_string(),
                    b.trim().to_string(),
                )),
            };
            let instruction_a = Instruction {
                source: a.trim().to_string(),
                instruction_type: String::from("BETWEEN"),
                offset: None,
                at: None,
                between: Some((
                    a.trim().to_string(),
                    location.trim().to_string(),
                    b.trim().to_string(),
                )),
            };
            let instruction_b = Instruction {
                source: b.trim().to_string(),
                instruction_type: String::from("BETWEEN"),
                offset: None,
                at: None,
                between: Some((
                    a.trim().to_string(),
                    location.trim().to_string(),
                    b.trim().to_string(),
                )),
            };
            HashMap::from([
                (location.trim(), vec![instruction_loc]),
                (a.trim(), vec![instruction_a]),
                (b.trim(), vec![instruction_b]),
            ])
        } else {
            HashMap::new()
        }
    }

    fn equation(&self) -> (Vec<(&str, i32)>, [i32; 2]) {
        let source = self.source.as_str();
        match self.instruction_type.as_str() {
            "AT" => {
                let (x, y) = self.at.unwrap();
                (vec![(source, 1)], [x, y])
            }
            "OFFSET" => {
                let (dx, dy, base) = self.offset.as_ref().unwrap();
                (vec![(source, 1), (base.as_str(), -1)], [*dx, *dy])
            }
            "BETWEEN" => {
                let (left, midpoint, right) = self.between.as_ref().unwrap();
                (
                    vec![
                        (midpoint.as_str(), 2),
                        (left.as_str(), -1),
                        (right.as_str(), -1),
                    ],
                    [0, 0],
                )
            }
            kind => unreachable!("unknown instruction type: {kind}"),
        }
    }

    fn print(&self) {
        let source = self.source.as_str();
        match self.instruction_type.as_str() {
            "OFFSET" => {
                let (dx, dy, base) = self.offset.as_ref().unwrap();
                println!("{source} = {base} + ({dx}, {dy})");
            }
            "AT" => {
                let (x, y) = self.at.unwrap();
                println!("{source} = ({x}, {y})");
            }
            "BETWEEN" => {
                let (left, midpoint, right) = self.between.as_ref().unwrap();
                if source == midpoint.as_str() {
                    println!("{source} = ({left} + {right}) / 2");
                } else if source == left.as_str() {
                    println!("{source} = 2 * {midpoint} - {right}");
                } else if source == right.as_str() {
                    println!("{source} = 2 * {midpoint} - {left}");
                }
            }
            _ => (),
        }
    }
}

fn execute(target: &str, instructions: &HashMap<&str, Instruction>) -> (i32, i32) {
    let target_self = instructions.get(target).unwrap();
    match target_self.instruction_type.as_str() {
        "OFFSET" => {
            let (d_x, d_y, a) = target_self.offset.clone().unwrap();
            let (a_x, b_x) = execute(&a, &instructions);
            (a_x + d_x, b_x + d_y)
        }
        "AT" => target_self.at.clone().unwrap(),
        "BETWEEN" => {
            let (a, b, c) = target_self.between.clone().unwrap();
            let (a_x, a_y) = execute(&a, &instructions);
            let (c_x, c_y) = execute(&c, &instructions);
            ((a_x + c_x) / 2, (a_y + c_y) / 2)
        }
        _ => (2, 2),
    }
}

fn related_instructions<'a>(
    target: &'a str,
    instructions_on_steroids: &'a HashMap<&str, Vec<Instruction>>,
    rules: &'a [(&str, Instruction)],
) -> Vec<&'a Instruction> {
    let initial = (HashSet::from([target]), HashSet::from([target]));
    let (_, connected) = std::iter::successors(Some(initial), |(frontier, seen)| {
        let next: HashSet<_> = frontier
            .iter()
            .flat_map(|&node| instructions_on_steroids.get(node).into_iter().flatten())
            .flat_map(|rule| rule.equation().0.into_iter().map(|(name, _)| name))
            .filter(|&name| !seen.contains(name))
            .collect();

        (!next.is_empty()).then(|| {
            let seen = seen.union(&next).copied().collect();
            (next, seen)
        })
    })
    .last()
    .unwrap();

    rules
        .iter()
        .filter_map(|(name, rule)| connected.contains(name).then_some(rule))
        .collect()
}

fn build_gauss_matrix<'a>(rules: Vec<&'a Instruction>) -> (Vec<Vec<f64>>, HashMap<&'a str, usize>) {
    let equations: Vec<_> = rules.into_iter().map(Instruction::equation).collect();
    let columns: HashMap<_, _> = equations
        .iter()
        .flat_map(|(terms, _)| terms.iter().map(|&(name, _)| name))
        .collect::<BTreeSet<_>>()
        .into_iter()
        .enumerate()
        .map(|(index, name)| (name, index))
        .collect();
    let variable_count = columns.len();

    let matrix = equations
        .into_iter()
        .map(|(terms, rhs)| {
            let mut row = vec![0.0; variable_count + 2];
            for (name, coefficient) in terms {
                row[columns[name]] += f64::from(coefficient);
            }
            row[variable_count..].copy_from_slice(&rhs.map(f64::from));
            row
        })
        .collect();
    (matrix, columns)
}

fn solve_matrix(mut matrix: Vec<Vec<f64>>, target_column: usize) -> (f64, f64) {
    let variable_count = matrix[0].len() - 2;
    let mut rank = 0;
    let mut target_pivot = None;

    for column in 0..variable_count {
        let Some(best) = (rank..matrix.len())
            .max_by(|&a, &b| matrix[a][column].abs().total_cmp(&matrix[b][column].abs()))
        else {
            break;
        };
        if matrix[best][column] == 0.0 {
            continue;
        }
        matrix.swap(rank, best);

        let (above, remaining) = matrix.split_at_mut(rank);
        let (pivot, below) = remaining.split_first_mut().unwrap();
        let divisor = pivot[column];
        for i in 0..pivot.len() {
            pivot[i] /= divisor;
        }
        for row in above.iter_mut().chain(below.iter_mut()) {
            let factor = row[column];
            if factor != 0.0 {
                for i in 0..row.len() {
                    row[i] -= factor * pivot[i];
                }
            }
            row[column] = 0.0;
        }

        if column == target_column {
            target_pivot = Some(rank);
        }
        rank += 1;
    }

    let row = &matrix[target_pivot.unwrap()];
    (row[variable_count], row[variable_count + 1])
}

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let contents = std::fs::read_to_string("day07.txt")?;
    let rules: Vec<_> = contents.lines().flat_map(Instruction::parse).collect();
    let instructions: HashMap<_, _> = rules.iter().cloned().collect();
    println!("Part 1: {:?}", execute("SHOVEL", &instructions));
    let instructions_on_steroids: HashMap<&str, Vec<Instruction>> = contents
        .lines()
        .map(Instruction::parse_on_steroids)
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
                    .cloned()
                    .collect();
                (key, values)
            })
            .collect()
        })
        .unwrap_or(HashMap::new());

    let related_instructions = related_instructions("X", &instructions_on_steroids, &rules);
    let (matrix, columns) = build_gauss_matrix(related_instructions);
    let (x, y) = solve_matrix(matrix, columns["X"]);
    println!("Part 2: {x},{y}");
    Ok(())
}
