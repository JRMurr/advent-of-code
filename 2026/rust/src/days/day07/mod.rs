use winnow::ascii::{alpha1, dec_int, dec_uint, line_ending, multispace0};
use winnow::combinator::{alt, separated, seq, terminated};
use winnow::prelude::*;

use crate::utils::grid::{Pos, Ray};


#[derive(Debug, Clone)]
struct Id<'a>(&'a str);

type Location<'a> = (Id<'a>, LocationArgs<'a>);

#[derive(Debug, Clone)]
enum LocationArgs<'a> {
    Exact(Pos),
    Relative {
        from: Id<'a>,
        rel: Ray
    },
    Between([Id<'a>; 2])
}

fn parse_id<'s>(input: &mut &'s str) -> ModalResult<Id<'s>> {
    alpha1.map(Id).parse_next(input)
}



fn parse_pos(input: &mut & str) -> ModalResult<Pos> {
    (dec_int, ",", dec_int).map(|(x, _, y)| Pos {col: x, row: y}).parse_next(input)
}

fn parse_location<'s>(input: &mut &'s str) -> ModalResult<Location<'s>> {
    let id = parse_id(input)?;
    " is ".parse_next(input)?;
    let args: LocationArgs<'s> = alt((
        ("at ", parse_pos).map(|(_, pos)| LocationArgs::Exact(pos)),
        (parse_pos, " from ", parse_id).map(|(pos, _, from)| LocationArgs::Relative { from, rel: Ray::from_pos(pos) }),
        ("between ", parse_id, " and ", parse_id).map(|(_, id1, _, id2)| LocationArgs::Between([id1, id2])),

    )).parse_next(input)?;
    Ok((id, args))
}

fn parse_locations<'s>(input: &mut &'s str) -> ModalResult<Vec<Location<'s>>> {
terminated(separated(1.., parse_location, line_ending), multispace0)
    .parse_next(input)
}

pub fn part1(input: &str) -> usize {
    let locations = parse_locations.parse(input).unwrap();
    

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
        assert_eq!(part1(EXAMPLE), 0);
    }

    #[test]
    #[ignore]
    fn part2_example() {
        assert_eq!(part2(EXAMPLE), 0);
    }
}
