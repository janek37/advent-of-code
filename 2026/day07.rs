use std::collections::HashMap;
use std::io;

pub fn main() {
    let instructions = parse_input();
    let shovel_location = resolve_location(&instructions, "SHOVEL");
    println!("{},{}", shovel_location.0, shovel_location.1);
    let barrel_location = resolve_location(&instructions, "X");
    println!("{},{}", barrel_location.0, barrel_location.1);
}

fn resolve_location(instructions: &[Instruction], needle: &str) -> (f32, f32) {
    let mut current_instructions = instructions.to_vec();
    loop {
        let substitution = current_instructions.iter().find_map(
            |i| try_extract_substitution(i, needle)
        );
        let mut new_instructions = Vec::new();
        for instruction in &current_instructions {
            if instruction.0.len() == 1 && instruction.0[0].0 == needle {
                return (instruction.1.0 / instruction.0[0].1 as f32, instruction.1.1 / instruction.0[0].1 as f32);
            }
            match &substitution {
                None => {
                    new_instructions.push(instruction.clone());
                },
                Some(subst) => {
                    let new_instruction = substitute(instruction, subst);
                    if !new_instruction.0.is_empty() {
                        new_instructions.push(new_instruction);
                    }
                }
            }
        }
        current_instructions = new_instructions;
    }
}

type Instruction = (Vec<(String, i64)>, (f32, f32));

fn substitute(instruction: &Instruction, substitution: &(String, Instruction)) -> Instruction {
    let new_rhs: Vec<_> = instruction.0.iter().flat_map(
        |(id, mult)|
        if id == &substitution.0 {
            multiply_rhs(&substitution.1.0, *mult)
        } else {
            vec![(id.clone(), *mult)]
        }
    ).collect();
    let subst_mult = instruction.0.iter().find_map(
        |(id, mult)| if id == &substitution.0 { Some(*mult) } else { None }
    ).unwrap_or(0);
    let new_lhs = (instruction.1.0 - substitution.1.1.0*subst_mult as f32, instruction.1.1 - substitution.1.1.1*subst_mult as f32);
    (simplify_rhs(&new_rhs), new_lhs)
}

fn simplify_rhs(rhs: &[(String, i64)]) -> Vec<(String, i64)> {
    let mut mult_by_id = HashMap::new();
    for (id, mult) in rhs.iter() {
        *mult_by_id.entry(id.clone()).or_insert(0) += mult;
    };
    mult_by_id.into_iter().filter(|(_id, mult)| *mult != 0).collect()
}

fn try_extract_substitution(instruction: &Instruction, needle: &str) -> Option<(String, Instruction)> {
    let mut factor = 1;
    while instruction.0.iter().all(|(_id, mult)| mult % (factor * 2) == 0) {
        factor *= 2;
    }
    instruction.0.iter().find_map(|(id, mult)| {
        if id == needle {
            None
        } else if *mult == -factor || *mult == factor {
            let new_lhs = instruction.0.iter().filter_map(
                |(id2, mult2)| if id2 == id { None } else { Some((id2.to_string(), mult2 / mult * -1)) }
            ).collect();
            let new_rhs = (instruction.1.0 / *mult as f32, instruction.1.1 / *mult as f32);
            Some((id.to_string(), (new_lhs, new_rhs)))
        } else {
            None
        }
    })
}

fn multiply_rhs(rhs: &[(String, i64)], mult: i64) -> Vec<(String, i64)> {
    rhs.iter().map(|(id, mult2)| (id.clone(), mult2 * mult)).collect()
}

fn parse_input() -> Vec<Instruction> {
    io::stdin().lines().map(|l| parse_instruction(&l.unwrap())).collect()
}

fn parse_instruction(line: &str) -> Instruction {
    let parts = line.split_whitespace().collect::<Vec<_>>();
    let location = parts[0].to_string();
    if parts.len() == 4 {
        (vec![(location, 1)], parse_pair(parts[3]))
    } else if parts.len() == 5 {
        (vec![(location, 1), (parts[4].to_string(), -1)], parse_pair(parts[2]))
    } else {
        (vec![(location, 2), (parts[3].to_string(), -1), (parts[5].to_string(), -1)], (0., 0.))
    }
}

fn parse_pair(s: &str) -> (f32, f32) {
    let parts = s.split_once(',').unwrap();
    (parts.0.parse().unwrap(), parts.1.parse().unwrap())
}
