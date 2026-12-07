use std::collections::HashMap;

use crate::utils::grid::Pos;

use petgraph::algo::dijkstra;
use petgraph::graphmap::UnGraphMap;
use winnow::ascii::{dec_uint, line_ending, multispace0};
use winnow::combinator::{separated, seq, terminated};
use winnow::prelude::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
struct LightId(usize);

#[derive(Debug, Clone)]
struct Connected {
    from: LightId,
    to: Vec<LightId>,
}

fn light_id(input: &mut &str) -> ModalResult<LightId> {
    dec_uint.map(LightId).parse_next(input)
}

fn light_line(input: &mut &str) -> ModalResult<Connected> {
    seq!(Connected {
        from: light_id,
        _: '-',
        to: separated(1.., light_id, ','),
    })
    .parse_next(input)
}

fn parse(input: &str) -> Vec<Connected> {
    terminated(separated(1.., light_line, line_ending), multispace0)
        .parse(input)
        .unwrap()
}

type SquareGraph = UnGraphMap<LightId, ()>;

fn get_graph(input: &str) -> SquareGraph {
    let connected = parse(input);

    let edges = connected
        .iter()
        .flat_map(|conn| conn.to.iter().map(|to| (conn.from, *to)));

    SquareGraph::from_edges(edges)
}

pub fn part1(input: &str) -> usize {
    use itertools::Itertools;
    let g = get_graph(input);

    // corners have 2 edges
    let corners: Vec<LightId> = g.nodes().filter(|n| g.neighbors(*n).count() == 2).collect();

    let dists: Vec<_> = corners
        .iter()
        .map(|&c| dijkstra(&g, c, None, |_| 1usize))
        .collect();

    let center = g.nodes().find(|node| {
        dists
            .iter()
            .map(|dist_map| dist_map.get(node).unwrap())
            .all_equal()
    });
    center.unwrap().0
}

type PosDist = (Pos, isize);

fn get_coord(id: LightId, grid: SquareGraph, points: HashMap<LightId, Pos>) -> Pos {
    use itertools::Itertools;
    let dists = dijkstra(&grid, id, None, |_| 1);

    let pairs: Vec<PosDist> = points
        .iter()
        .map(|(id, pos)| (*pos, *dists.get(id).unwrap()))
        .collect();

    let us = pairs
        .iter()
        .flat_map(|&(p, d)| [p.row + p.col - d, p.row + p.col + d]);
    // .collect();
    let vs = pairs
        .iter()
        .flat_map(|&(p, d)| [p.row - p.col - d, p.row - p.col + d]);
    // .collect();

    for (u, v) in us.cartesian_product(vs) {
        let p = Pos {
            row: (u + v) / 2,
            col: (u - v) / 2,
        };
        if pairs.iter().all(|&(a, d)| a.manhattan(p) == d) {
            return p;
        }
    }

    // Pos { row: y, col: x }
    unreachable!()
}

pub fn part2(input: &str) -> usize {
    let g = get_graph(input);

    let points = HashMap::from([
        (LightId(1), Pos::new(47, 30)),
        (LightId(2), Pos::new(29, 59)),
        (LightId(3), Pos::new(56, 35)),
    ]);

    dbg!(get_coord(LightId(2026), g, points));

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
        let g = get_graph(EXAMPLE);
        let points = HashMap::from([
            (LightId(1), Pos::new(11, 20)),
            (LightId(2), Pos::new(10, 22)),
            (LightId(3), Pos::new(12, 20)),
        ]);

        assert_eq!(get_coord(LightId(7), g, points), Pos::new(12, 22));
    }
}
