use std::collections::HashSet;

use winnow::ascii::{line_ending, space1};
use winnow::combinator::{alt, delimited, eof, separated, terminated};
use winnow::prelude::*;
use winnow::token::any;

#[derive(Debug, Clone)]
enum Button {
    Append(u8),
    Mul(u8),
    Div(u8),
    Replace { from: u8, to: u8 },
    Oct,
    Backspace,
}

fn replace_digit(n: usize, from: usize, to: usize) -> usize {
    let (mut rest, mut p, mut out) = (n, 1, 0);
    loop {
        let d = rest % 10;
        let d = if d == from { to } else { d };
        out += d * p;
        rest /= 10;
        if rest == 0 {
            break;
        }
        p *= 10;
    }
    out
}

fn oct(n: usize) -> usize {
    let (mut rest, mut p, mut out) = (n, 1, 0);
    loop {
        out += (rest % 8) * p;
        rest /= 8;
        if rest == 0 {
            break;
        }
        p *= 10;
    }
    out
}

impl Button {
    pub fn eval(&self, screen: usize) -> usize {
        match *self {
            Button::Append(digit) => (screen * 10) + usize::from(digit),
            Button::Mul(digit) => screen * usize::from(digit),
            Button::Div(digit) => screen / usize::from(digit),
            Button::Replace { from, to } => {
                replace_digit(screen, usize::from(from), usize::from(to))
            }
            Button::Oct => oct(screen),
            Button::Backspace => screen / 10,
        }
    }

    // p2 caps at 4 digit display
    pub fn eval_capped(&self, screen: usize) -> usize {
        let maybe = self.eval(screen);

        if maybe > 9999 {
            return screen;
        }

        maybe
    }
}

fn digit(input: &mut &str) -> ModalResult<u8> {
    any.verify_map(|c: char| c.to_digit(10).map(|d| d as u8))
        .parse_next(input)
}

fn button(input: &mut &str) -> ModalResult<Button> {
    let variants = alt((
        "oct".value(Button::Oct),
        "bksp".value(Button::Backspace),
        ('*', digit).map(|(_, d)| Button::Mul(d)),
        ('/', digit).map(|(_, d)| Button::Div(d)),
        (digit, "->", digit).map(|(from, _, to)| Button::Replace { from, to }),
        digit.map(|d| Button::Append(d)),
    ));
    delimited('[', variants, ']').parse_next(input)
}

fn buttons(input: &mut &str) -> ModalResult<Vec<Button>> {
    separated(1.., button, space1).parse_next(input)
}

fn line(input: &mut &str) -> ModalResult<Vec<Button>> {
    terminated(buttons, alt((line_ending, eof))).parse_next(input)
}

pub fn part1(input: &str) -> usize {
    let buttons = line.parse(input).unwrap();

    // use itertools::Itertools;
    // let presses =
    //     (0..=3).flat_map(|k| itertools::repeat_n(buttons.iter(), k).multi_cartesian_product());

    let mut seen: HashSet<usize> = HashSet::new();
    let mut frontier = vec![0];
    seen.insert(0);

    for _ in 0..3 {
        let mut next = Vec::new();

        for num in &frontier {
            for button in &buttons {
                let value = button.eval(*num);
                if seen.insert(value) {
                    next.push(value);
                }
            }
        }

        frontier = next;
    }

    seen.iter().sum()
}

pub fn part2(input: &str) -> usize {
    let buttons = line.parse(input).unwrap();

    let mut seen: HashSet<usize> = HashSet::new();
    let mut frontier = vec![0];
    seen.insert(0);

    while !frontier.is_empty() {
        let mut next = Vec::new();

        for num in dbg!(&frontier) {
            for button in &buttons {
                let value = button.eval_capped(*num);
                if seen.insert(value) {
                    next.push(value);
                }
            }
        }

        frontier = next;
    }

    seen.iter().sum()
}

#[cfg(test)]
mod tests {
    use super::*;

    const EXAMPLE: &str = include_str!("in.example");

    // TODO: set expected answers from the puzzle text
    #[test]
    #[ignore]
    fn part1_example() {
        assert_eq!(part1(EXAMPLE), 0);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 0);
    }

    #[test]
    #[ignore]
    fn replace() {
        assert_eq!(replace_digit(12315, 1, 7), 72375);
    }

    #[test]
    #[ignore]
    fn test_oct() {
        assert_eq!(oct(9), 11);
        assert_eq!(oct(11), 13);
        assert_eq!(oct(9 * 9), 121);
    }

    #[test]
    #[ignore]
    fn capped_eval() {
        assert_eq!(Button::Mul(2).eval_capped(4096), 8192);
        assert_eq!(Button::Mul(2).eval_capped(8192), 8192);
    }
}
