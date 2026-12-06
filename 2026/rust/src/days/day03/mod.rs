use crate::utils::grid::{Grid, Pos};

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

fn square_exists(grid: &Grid<Tile>, coords: &SquareCords) -> bool {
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
            square_exists(grid, &coords)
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
