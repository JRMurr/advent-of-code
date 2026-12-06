use crate::utils::grid::{Grid, Pos, Ray, Rotation};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum Tile {
    Tree,
    Ground,
}

impl TryFrom<u8> for Tile {
    type Error = u8;

    fn try_from(byte: u8) -> Result<Self, u8> {
        match byte {
            b'#' => Ok(Tile::Tree),
            b'.' => Ok(Tile::Ground),
            other => Err(other),
        }
    }
}

type SquareCords = [Pos; 4];

fn get_square_cords(offset: Pos, size: usize) -> SquareCords {
    let size: isize = size.try_into().expect("dont make that big of a square....");
    [
        offset + Pos::new(0, 0),
        offset + Pos::new(0, size),
        offset + Pos::new(size, 0),
        offset + Pos::new(size, size),
    ]
}

fn coords_exist(grid: &Grid<Tile>, coords: &SquareCords) -> bool {
    coords.iter().all(|p| grid.get(*p) == Some(&Tile::Tree))
}

fn num_top_left(grid: &Grid<Tile>, pos: Pos) -> usize {
    let max_size = {
        let max_width = grid.width() - pos.col_usize();
        let max_height = grid.height() - pos.row_usize();
        std::cmp::max(max_height, max_width)
    };

    (1..max_size)
        .filter(|size| {
            let coords = get_square_cords(pos, *size);
            coords_exist(grid, &coords)
        })
        .count()
}

pub fn part1(input: &str) -> usize {
    let grid: Grid<Tile> = input.parse().unwrap();
    let trees: Vec<_> = grid
        .iter()
        .filter_map(|(p, tile)| (*tile == Tile::Tree).then_some(p))
        .collect();
    // for each pos see how many squares its the top left of

    trees.iter().fold(0, |acc, p| acc + num_top_left(&grid, *p))
}

fn is_square_top(grid: &Grid<Tile>, [a, b]: [Pos; 2]) -> bool {
    let ray = Ray::between(a, b);

    let rotated = ray.rotate(Rotation::Clockwise);

    let c = a + rotated;
    let d = b + rotated;

    coords_exist(grid, &[a, b, c, d])
}

pub fn part2(input: &str) -> usize {
    use itertools::Itertools;
    let grid: Grid<Tile> = input.parse().unwrap();
    let trees: Vec<_> = grid
        .iter()
        .filter_map(|(p, tile)| (*tile == Tile::Tree).then_some(p))
        .collect();

    // let by_vector = trees
    //     .iter()
    //     .array_combinations()
    //     .into_group_map_by(|[a, b]| (**b - **a).undirected());

    // for [a, b] in trees.into_iter().array_combinations() {
    //     let ray = Ray::between(a, b);

    //     let rotated = ray.rotate(Rotation::Clockwise);

    //     let c = a + rotated;
    //     let d = b + rotated;
    // }

    // trees.iter().fold(0, |acc, p| acc + num_top_left(&grid, *p))

    trees
        .into_iter()
        .array_combinations()
        .filter(|pair| is_square_top(&grid, *pair))
        .count()
        / 2
}

#[cfg(test)]
mod tests {
    use super::*;
    use indoc::indoc;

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
        const SAMPLE: &str = indoc! {"
            ..#..
            .....
            #...#
            .....
            ..#..
        "};

        assert_eq!(part2(SAMPLE), 1);
    }
}
