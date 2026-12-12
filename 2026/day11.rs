use std::io;
use std::rc::Rc;

pub fn main() {
    let instructions = parse_input();
    println!("{}", run_instructions(2026, &instructions));
    println!("{}", count_location_ids(2026, &instructions));
}

fn run_instructions(input: i64, instructions: &[Instruction]) -> i64 {
    instructions.iter().fold(input, |acc, i| i.eval(acc))
}

fn count_location_ids(item: i64, instructions: &[Instruction]) -> usize {
    let bag = instructions.iter().rev().fold(Bag::from_int(item), |b, i| i.reverse_bag(&b));
    bag.count
}

#[derive(Clone)]
struct Bag {
    min: i64,
    max: i64,
    count: usize,
    action: Action,
    content: Rc<Vec<Values>>,
}

impl Bag {
    fn from_int(n: i64) -> Self {
        Bag {
            min: n,
            max: n,
            count: 1,
            action: Action::Add(0),
            content: Rc::new(vec![Values::One(n)]),
        }
    }

    fn from(action: Action, content: Rc<Vec<Values>>) -> Self {
        let extreme1 = action.eval(content.iter().map(|v| v.min()).min().unwrap());
        let extreme2 = action.eval(content.iter().map(|v| v.max()).max().unwrap());
        Bag {
            min: extreme1.min(extreme2),
            max: extreme1.max(extreme2),
            count: content.iter().map(|v| v.count()).sum(),
            action,
            content,
        }
    }

    fn filter(&self, condition: Condition) -> Option<Self> {
        if condition.eval(self.min) && condition.eval(self.max) {
            Some(self.clone())
        } else if !condition.eval(self.min) && !condition.eval(self.max) {
            None
        } else {
            let adjusted = condition.adjust(self.action.reverse());
            let filtered_content: Vec<_> = self.content.iter().filter_map(
                |values| values.filter(adjusted)
            ).collect();
            (!filtered_content.is_empty()).then_some(Bag::from(self.action, Rc::new(filtered_content)))
        }
    }
}

#[derive(Clone)]
enum Values {
    Many(Bag),
    One(i64),
}

impl Values {
    fn filter(&self, condition: Condition) -> Option<Self> {
        match self {
            Values::Many(bag) => bag.filter(condition).map(Values::Many),
            &Values::One(n) => condition.eval(n).then_some(Values::One(n)),
        }
    }

    fn min(&self) -> i64 {
        match self {
            Values::Many(bag) => bag.min,
            Values::One(n) => *n,
        }
    }

    fn max(&self) -> i64 {
        match self {
            Values::Many(bag) => bag.max,
            Values::One(n) => *n,
        }
    }

    fn count(&self) -> usize {
        match self {
            Values::Many(bag) => bag.count,
            Values::One(_) => 1,
        }
    }
}

struct Instruction {
    condition: Condition,
    action: Action,
}

impl Instruction {
    fn eval(&self, acc: i64) -> i64 {
        if self.condition.eval(acc) {
            self.action.eval(acc)
        } else {
            acc
        }
    }

    fn reverse_bag(&self, bag: &Bag) -> Bag {
        if self.condition == Condition::None {
            return self.action.reverse().eval_bag(bag);
        }
        let unchanged = bag.filter(self.condition.reverse());
        let reversed = self.action.reverse().eval_bag(bag).filter(self.condition);
        let content = [unchanged, reversed].into_iter().flatten().map(Values::Many).collect();
        Bag::from(Action::Add(0), Rc::new(content))
    }
}

#[derive(Copy, Clone, Eq, PartialEq)]
enum Condition {
    LessThan(i64),
    MoreThan(i64),
    None,
}

impl Condition {
    fn eval(&self, acc: i64) -> bool {
        match *self {
            Condition::LessThan(v) => acc < v,
            Condition::MoreThan(v) => acc > v,
            Condition::None => true,
        }
    }

    fn reverse(&self) -> Self {
        match *self {
            Condition::LessThan(v) => Condition::MoreThan(v-1),
            Condition::MoreThan(v) => Condition::LessThan(v+1),
            Condition::None => Condition::None,
        }
    }

    fn adjust(&self, action: Action) -> Self {
        match (action, self) {
            (Action::Add(v1), Condition::LessThan(v2)) => Condition::LessThan(v2 + v1),
            (Action::Add(v1), Condition::MoreThan(v2)) => Condition::MoreThan(v2 + v1),
            (Action::Sub(v1), Condition::LessThan(v2)) => Condition::MoreThan(v1 - v2),
            (Action::Sub(v1), Condition::MoreThan(v2)) => Condition::LessThan(v1 - v2),
            (_, Condition::None) => Condition::None,
        }
    }
}

#[derive(Copy, Clone)]
enum Action {
    Add(i64),
    Sub(i64),
}

impl Action {
    fn eval(&self, acc: i64) -> i64 {
        match self {
            Action::Add(v) => v + acc,
            Action::Sub(v) => v - acc,
        }
    }

    fn eval_bag(&self, bag: &Bag) -> Bag {
        Bag::from(self.combine(bag.action), bag.content.clone())
    }

    fn reverse(&self) -> Self {
        match self {
            Action::Add(v) => Action::Add(-v),
            &sub => sub,
        }
    }

    fn combine(&self, other: Action) -> Action {
        match (other, *self) {
            (Action::Add(v1), Action::Add(v2)) => Action::Add(v2 + v1),
            (Action::Sub(v1), Action::Sub(v2)) => Action::Add(v2 - v1),
            (Action::Add(v1), Action::Sub(v2)) => Action::Sub(v2 - v1),
            (Action::Sub(v1), Action::Add(v2)) => Action::Sub(v2 + v1),
        }
    }
}

fn parse_input() -> Vec<Instruction> {
    io::stdin().lines().map(|s| parse_instruction(&s.unwrap())).collect()
}

fn parse_instruction(s : &str) -> Instruction {
    let parts: Vec<_> = s.split_whitespace().collect();
    let condition = if parts.len() > 5 {
        let value = parts[8].parse().unwrap();
        if parts[7] == "<" { Condition::LessThan(value) } else { Condition::MoreThan(value) }
    } else {
        Condition::None
    };
    let action = if parts[3] == "+" {
        Action::Add(parts[4].parse().unwrap())
    } else {
        Action::Sub(parts[2].parse().unwrap())
    };
    Instruction { condition, action }
}
