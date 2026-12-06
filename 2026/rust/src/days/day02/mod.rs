use std::iter::Cycle;

const WAYPOINTS: &str = "roygbv";

#[derive(Debug)]
struct Machine {
    program: Vec<char>,

    waypoints: Cycle<std::str::Chars<'static>>,
    // pc: usize,
    pos: usize,
}

impl Machine {
    pub fn new(input: &str) -> Self {
        let line = input.lines().next().unwrap();
        Self {
            program: line.chars().collect(),
            waypoints: WAYPOINTS.chars().cycle(),
            pos: 0,
        }
    }

    // pub fn step(&mut self) -> char {}

    pub fn run(&mut self) {
        // start on red
        self.waypoints.next();

        for wanted in &self.program {
            loop {
                self.pos += 1;
                let next = self.waypoints.next().unwrap();
                if next == *wanted {
                    break;
                }
            }
        }
    }
}

pub fn part1(input: &str) -> usize {
    let mut machine = Machine::new(input);

    machine.run();
    machine.pos
}

pub fn part2(_input: &str) -> usize {
    0
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLE: &str = include_str!("in.example");

    // TODO: set expected answers from the puzzle text
    #[test]
    fn part1_examples() {
        assert_eq!(part1("obbvb"), 16);
        assert_eq!(part1("roygbv"), 11);
        assert_eq!(part1("vbgyor"), 30);
        assert_eq!(part1("vvvvvv"), 35);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 0);
    }
}
