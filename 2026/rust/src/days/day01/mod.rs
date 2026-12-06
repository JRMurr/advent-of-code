use std::{cmp::Reverse, collections::HashMap};

pub fn part1(input: &str) -> usize {
    let numbers: Result<Vec<usize>, _> = input.lines().map(|s| s.parse::<usize>()).collect();
    let numbers = numbers.unwrap();

    let counts: HashMap<usize, usize> = numbers.into_iter().fold(HashMap::new(), |mut acc, id| {
        *acc.entry(id).or_insert(0) += 1;
        acc
    });

    let mut pairs: Vec<_> = counts.iter().collect();

    pairs.sort_by_key(|&(_, count)| Reverse(count));

    let top = &pairs[..3];

    top.iter().map(|x| x.0).product()
}

pub fn part2(input: &str) -> usize {
    let numbers: Result<Vec<usize>, _> = input.lines().map(|s| s.parse::<usize>()).collect();
    let numbers = numbers.unwrap();

    let counts: HashMap<usize, usize> = numbers.into_iter().fold(HashMap::new(), |mut acc, id| {
        *acc.entry(id).or_insert(0) += 1;
        acc
    });

    let mut pairs: Vec<_> = counts.iter().collect();

    pairs.sort_by_key(|&(_, count)| count);

    let top = &pairs[..3];

    top.iter().map(|x| x.0).product()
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
}
