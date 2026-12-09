use std::collections::HashMap;

use crate::utils::grid::{Pos, Ray};
use petgraph::algo::toposort;
use petgraph::graphmap::DiGraphMap;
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

fn try_resolve(loc_args: LocationArgs, id_pos: &HashMap<Id, Pos>) -> Option<Pos> {
    match loc_args {
        LocationArgs::Exact(pos) => Some(pos),
        LocationArgs::Relative { from, rel } => Some(*id_pos.get(&from)? + rel),
        LocationArgs::Between([id1, id2]) => {
            let a = id_pos.get(&id1)?;
            let b = id_pos.get(&id2)?;
            Some(Pos {
                col: (a.col + b.col) / 2,
                row: (a.row + b.row) / 2,
            })
        }
    }
}

fn get_id<'s>(input: &'s str, target: Id<'s>) -> Pos {
    let locations = parse_locations.parse(input).unwrap();
    let id_loc = HashMap::<Id, LocationArgs>::from_iter(locations);

    // (parent, child) child needs to be resolved for parent to be resolved
    let mut id_deps: Vec<(Id, Id)> = Vec::with_capacity(id_loc.len());
    // let mut id_deps = HashMap::<Id, HashSet<Id>>::with_capacity(id_loc.len());
    let mut id_pos = HashMap::<Id, Pos>::new();

    let mut frontier = vec![target];

    while !frontier.is_empty() {
        let mut next = Vec::new();
        for id in frontier {
            match id_loc
                .get(&id)
                .expect(&format!("could not find {}", id.0))
                .clone()
            {
                LocationArgs::Exact(pos) => {
                    id_pos.insert(id, pos);
                }
                LocationArgs::Relative { from, .. } => {
                    next.push(from);
                    id_deps.push((id, from));
                }
                LocationArgs::Between([id1, id2]) => {
                    next.push(id1);
                    next.push(id2);
                    id_deps.push((id, id1));
                    id_deps.push((id, id2));
                }
            }
        }
        frontier = next;
    }

    // for (&id, &loc_args) in &id_loc {
    //     match loc_args {
    //         LocationArgs::Exact(pos) => {
    //             id_pos.insert(id, pos);
    //         }
    //         LocationArgs::Relative { from, .. } => {
    //             id_deps.push((id, from));
    //         }
    //         LocationArgs::Between([id1, id2]) => {
    //             id_deps.push((id, id1));
    //             id_deps.push((id, id2));
    //         }
    //     }
    // }

    let g: DiGraphMap<Id, ()> = DiGraphMap::from_edges(id_deps);

    let topo = dbg!(toposort(&g, None).unwrap());

    // dbg!(topo)

    for id in topo.iter().rev() {
        id_pos.insert(
            *id,
            try_resolve(id_loc[&id], &id_pos).expect("should work...."),
        );
    }

    id_pos[&target]
}

pub fn part1(input: &str) -> usize {
    println!("{}", get_id(input, Id("SHOVEL")).xy());

    0
}

pub fn part2(input: &str) -> usize {
    println!("{}", get_id(input, Id("X")).xy());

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
            get_id(EXAMPLE, Id("SHOVEL")),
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
