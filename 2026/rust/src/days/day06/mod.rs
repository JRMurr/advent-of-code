use petgraph::algo::dijkstra;
use petgraph::graphmap::UnGraphMap;
use winnow::ascii::{dec_uint, line_ending, multispace0};
use winnow::combinator::{separated, seq, terminated};
use winnow::prelude::*;

// #[derive(Debug, Clone)]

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

pub fn part1(input: &str) -> usize {
    use itertools::Itertools;
    let connected = parse(input);

    let edges = connected
        .iter()
        .flat_map(|conn| conn.to.iter().map(|to| (conn.from, *to)));

    let g = SquareGraph::from_edges(edges);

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
