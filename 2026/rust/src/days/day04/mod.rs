// r o y g b v

fn shortest(line: &str) -> usize {
    // strip starting and ending ? since those are free
    let line = line.trim_matches('?');
    if line.is_empty() {
        // full ? so any 1 char works
        return 1;
    }

    0
}

pub fn part1(input: &str) -> usize {
    input.lines().map(shortest).sum()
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
        assert_eq!(shortest("rgbrgbrgbr"), 3);
        assert_eq!(shortest("?rv"), 2);
        assert_eq!(shortest("o??v???y"), 5);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 0);
    }
}
