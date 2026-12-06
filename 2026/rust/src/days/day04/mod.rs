// r o y g b v

// fn matches(line: &str, pat: impl AsRef<str>) -> bool {
//     let pat = pat.as_ref();

//     let cycled = pat.chars().cycle();

//     for (char, pat_char) in line.chars().zip(cycled) {
//         match (char, pat_char) {
//             ('?', _) => continue,
//             (x, y) if x == y => continue,
//             _ => return false,
//         }
//     }

//     return true;
// }

use std::collections::HashMap;

fn fits(line: impl AsRef<str>, p: usize) -> bool {
    let mut groups: HashMap<usize, char> = HashMap::with_capacity(p);
    for (i, char) in line.as_ref().chars().enumerate() {
        if char == '?' {
            continue;
        }
        let group = i % p;

        if *groups.entry(group).or_insert(char) != char {
            return false;
        }
    }
    return true;
}

fn shortest(line: impl AsRef<str>) -> usize {
    // this would break ??bg?v?? needing bvbg
    // // strip starting and ending ? since those are free
    // let line = line.trim_matches('?');
    // if line.is_empty() {
    //     // full ? so any 1 char works
    //     return 1;
    // }

    (1..).find(|&p| fits(line.as_ref(), p)).unwrap()
}

pub fn part1(input: &str) -> usize {
    input.lines().map(shortest).sum()
}

pub fn part2(input: &str) -> usize {
    let mut text = String::from(input);
    text.retain(|c| c != '\n' && c != '\r');

    shortest(text)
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
        assert_eq!(shortest("??bg?v??"), 4);
        assert_eq!(shortest("o??v???y"), 5);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 16);
    }
}
