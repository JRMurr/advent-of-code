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

fn press_buttons(buttons: Vec<Button>) -> usize {
    let mut screen = 0;

    for button in buttons {
        screen = button.eval(screen);
    }

    return screen;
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

pub fn part2(_input: &str) -> usize {
    0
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
}
