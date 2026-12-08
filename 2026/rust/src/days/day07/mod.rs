use std::collections::{HashMap, HashSet};

use crate::utils::grid::{Pos, Ray};
use winnow::ascii::{alpha1, digit1, line_ending, multispace0};
use winnow::combinator::{alt, opt, separated, terminated};
use winnow::prelude::*;
use winnow::token::one_of;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct Id<'a>(&'a str);

type Location<'a> = (Id<'a>, LocationArgs<'a>);

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
enum LocationArgs<'a> {
    Exact(Pos),
    Relative { from: Id<'a>, rel: Ray },
    Between([Id<'a>; 2]),
}

fn parse_id<'s>(input: &mut &'s str) -> ModalResult<Id<'s>> {
    alpha1.map(Id).parse_next(input)
}

// dec_int does not handle signed zero
fn parse_int(input: &mut &str) -> ModalResult<isize> {
    (opt(one_of(['+', '-'])), digit1)
        .take()
        .try_map(str::parse)
        .parse_next(input)
}

fn parse_pos(input: &mut &str) -> ModalResult<Pos> {
    (parse_int, ",", parse_int)
        .map(|(x, _, y)| Pos { col: x, row: y })
        .parse_next(input)
}

fn parse_location<'s>(input: &mut &'s str) -> ModalResult<Location<'s>> {
    let id = parse_id(input)?;
    " is ".parse_next(input)?;
    let args: LocationArgs<'s> = alt((
        ("at ", parse_pos).map(|(_, pos)| LocationArgs::Exact(pos)),
        (parse_pos, " from ", parse_id).map(|(pos, _, from)| LocationArgs::Relative {
            from,
            rel: Ray::from_pos(pos),
        }),
        ("between ", parse_id, " and ", parse_id)
            .map(|(_, id1, _, id2)| LocationArgs::Between([id1, id2])),
    ))
    .parse_next(input)?;
    Ok((id, args))
}

fn parse_locations<'s>(input: &mut &'s str) -> ModalResult<Vec<Location<'s>>> {
    terminated(separated(1.., parse_location, line_ending), multispace0).parse_next(input)
}

fn resolve<'a>(
    id: Id<'a>,
    id_loc: &HashMap<Id<'a>, LocationArgs<'a>>,
    id_pos: &mut HashMap<Id<'a>, Pos>,
) -> Pos {
    if let Some(&pos) = id_pos.get(&id) {
        return pos;
    }

    let pos = match id_loc[&id] {
        LocationArgs::Exact(pos) => pos,
        LocationArgs::Relative { from, rel } => resolve(from, id_loc, id_pos) + rel,
        LocationArgs::Between([a, b]) => {
            let a = resolve(a, id_loc, id_pos);
            let b = resolve(b, id_loc, id_pos);
            Pos {
                col: (a.col + b.col) / 2,
                row: (a.row + b.row) / 2,
            }
        }
    };

    id_pos.insert(id, pos);
    pos
}

fn get_shovel<'s>(input: &'s str) -> Pos {
    let locations = parse_locations.parse(input).unwrap();
    let id_loc = HashMap::from_iter(locations);

    resolve(Id("SHOVEL"), &id_loc, &mut HashMap::new())
}

pub fn part1(input: &str) -> usize {
    println!("{}", get_shovel(input).xy());

    0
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
        assert_eq!(
            get_shovel(EXAMPLE),
            Pos {
                col: 10185,
                row: 13797
            }
        );
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 0);
    }
}
