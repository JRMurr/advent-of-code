// "roygbv"
// const WAYPOINTS: &str = "roygbv";
const WAYPOINTS: [char; 6] = ['r', 'o', 'y', 'g', 'b', 'v'];

fn get_way_idx(idx: usize) -> char {
    WAYPOINTS[idx % 6]
}

#[derive(Debug)]
struct Waypoints {
    idx: usize,
}

impl Waypoints {
    pub fn new() -> Self {
        Self { idx: 0 }
    }

    pub fn curr(&self) -> char {
        get_way_idx(self.idx)
    }

    // pub fn prev(&mut self) -> char {
    //     if self.idx == 0 {
    //         self.idx = 6;
    //     }
    //     self.idx -= 1;
    //     self.curr()
    // }

    pub fn next(&mut self) -> char {
        self.idx += 1;
        self.curr()
    }
}

#[derive(Debug)]
struct Machine {
    program: Vec<char>,

    waypoints: Waypoints,
    // pc: usize,
    pos: usize,
}

impl Machine {
    pub fn new(input: &str) -> Self {
        let line = input.lines().next().unwrap();
        Self {
            program: line.chars().collect(),
            waypoints: Waypoints::new(),
            pos: 0,
        }
    }

    pub fn re_org(&mut self) {
        const ORDER: [char; 6] = ['r', 'v', 'b', 'g', 'y', 'o'];
        self.program
            .sort_by_key(|c| ORDER.iter().position(|o| o == c));
    }

    pub fn run(&mut self) {
        for wanted in &self.program {
            loop {
                self.pos += 1;
                let next = self.waypoints.next();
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

pub fn part2(input: &str) -> usize {
    let mut machine = Machine::new(input);

    machine.re_org();

    machine.run();
    machine.pos
}

#[cfg(test)]
mod tests {
    use super::*;

    // const EXAMPLE: &str = include_str!("in.example");

    // TODO: set expected answers from the puzzle text
    #[test]
    #[ignore]
    fn part1_examples() {
        assert_eq!(part1("obbvb"), 16);
        assert_eq!(part1("roygbv"), 11);
        assert_eq!(part1("vbgyor"), 30);
        assert_eq!(part1("vvvvvv"), 35);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2("rybryb"), 32);
    }
}
