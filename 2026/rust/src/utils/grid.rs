use std::ops::{Add, Index, IndexMut, Sub};
use std::str::FromStr;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Pos {
    pub row: isize,
    pub col: isize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Ray(Pos);

pub enum Rotation {
    Clockwise,
    CounterClockwise,
}

impl Pos {
    pub const fn new(row: isize, col: isize) -> Self {
        Self { row, col }
    }

    pub fn row_usize(self) -> usize {
        usize::try_from(self.row).expect("negative row")
    }

    pub fn col_usize(self) -> usize {
        usize::try_from(self.col).expect("negative col")
    }

    /// if treating pos as a "ray"/vector makes it undirected so -v and v are the same
    pub fn undirected(self) -> Ray {
        let points_backward = self.row < 0 || (self.row == 0 && self.col < 0);
        if points_backward {
            return Ray(Pos::new(-self.row, -self.col));
        }

        Ray(self)
    }

    pub fn manhattan(self, other: Pos) -> isize {
        (self.row - other.row).abs() + (self.col - other.col).abs()
    }

    pub fn xy(self) -> String {
        format!("{},{}", self.col, self.row)
    }
}

impl Ray {
    pub fn from_pos(from: Pos) -> Self {
        Self(from)
    }

    pub fn between(from: Pos, to: Pos) -> Self {
        Self(to - from)
    }

    /// Quarter turn. Rows grow downward, so clockwise maps up to right.
    pub fn rotate(self, rotation: Rotation) -> Ray {
        let Pos { row, col } = self.0;
        match rotation {
            Rotation::Clockwise => Ray(Pos::new(col, -row)),
            Rotation::CounterClockwise => Ray(Pos::new(-col, row)),
        }
    }
}

impl Add for Pos {
    type Output = Pos;

    fn add(self, other: Pos) -> Pos {
        Pos::new(self.row + other.row, self.col + other.col)
    }
}

impl Add<Ray> for Pos {
    type Output = Pos;

    fn add(self, rhs: Ray) -> Pos {
        self + rhs.0
    }
}

impl Sub for Pos {
    type Output = Pos;

    fn sub(self, other: Pos) -> Pos {
        Pos::new(self.row - other.row, self.col - other.col)
    }
}

pub enum Connectivity {
    Orthogonal,
    WithDiagonals,
}

const ORTHOGONAL: [Pos; 4] = [
    Pos::new(-1, 0),
    Pos::new(0, 1),
    Pos::new(1, 0),
    Pos::new(0, -1),
];
const DIAGONAL: [Pos; 4] = [
    Pos::new(-1, -1),
    Pos::new(-1, 1),
    Pos::new(1, 1),
    Pos::new(1, -1),
];

#[derive(Debug, PartialEq, Eq)]
pub enum ParseGridError<E> {
    Ragged { row: usize },
    Tile(E),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Grid<T> {
    cells: Vec<T>,
    width: usize,
    height: usize,
}

impl<T: TryFrom<u8>> FromStr for Grid<T> {
    type Err = ParseGridError<T::Error>;

    fn from_str(input: &str) -> Result<Self, Self::Err> {
        let width = input.lines().next().map_or(0, str::len);
        let mut cells = Vec::new();
        let mut height = 0;

        for (row, line) in input.lines().enumerate() {
            if line.len() != width {
                return Err(ParseGridError::Ragged { row });
            }

            for byte in line.bytes() {
                cells.push(T::try_from(byte).map_err(ParseGridError::Tile)?);
            }

            height += 1;
        }

        Ok(Self {
            cells,
            width,
            height,
        })
    }
}

impl<T> Grid<T> {
    pub fn width(&self) -> usize {
        self.width
    }

    pub fn height(&self) -> usize {
        self.height
    }

    fn index_of(&self, pos: Pos) -> Option<usize> {
        let row = usize::try_from(pos.row).ok()?;
        let col = usize::try_from(pos.col).ok()?;
        if row >= self.height || col >= self.width {
            return None;
        }

        Some(row * self.width + col)
    }

    fn pos_of(&self, index: usize) -> Pos {
        Pos::new((index / self.width) as isize, (index % self.width) as isize)
    }

    pub fn get(&self, pos: Pos) -> Option<&T> {
        self.index_of(pos).map(|i| &self.cells[i])
    }

    pub fn get_mut(&mut self, pos: Pos) -> Option<&mut T> {
        self.index_of(pos).map(|i| &mut self.cells[i])
    }

    pub fn iter(&self) -> impl Iterator<Item = (Pos, &T)> {
        self.cells
            .iter()
            .enumerate()
            .map(|(i, tile)| (self.pos_of(i), tile))
    }

    pub fn find(&self, target: &T) -> Option<Pos>
    where
        T: PartialEq,
    {
        self.cells
            .iter()
            .position(|tile| tile == target)
            .map(|i| self.pos_of(i))
    }

    pub fn neighbors(
        &self,
        pos: Pos,
        connectivity: Connectivity,
    ) -> impl Iterator<Item = Pos> + '_ {
        let diagonals: &[Pos] = match connectivity {
            Connectivity::Orthogonal => &[],
            Connectivity::WithDiagonals => &DIAGONAL,
        };

        ORTHOGONAL
            .iter()
            .chain(diagonals)
            .map(move |&offset| pos + offset)
            .filter(|&next| self.index_of(next).is_some())
    }
}

impl<T> Index<Pos> for Grid<T> {
    type Output = T;

    fn index(&self, pos: Pos) -> &T {
        self.get(pos).expect("pos out of bounds")
    }
}

impl<T> IndexMut<Pos> for Grid<T> {
    fn index_mut(&mut self, pos: Pos) -> &mut T {
        self.get_mut(pos).expect("pos out of bounds")
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SAMPLE: &str = "ab\ncd\nef\n";

    #[test]
    fn parses_dimensions_and_cells() {
        let grid: Grid<u8> = SAMPLE.parse().unwrap();

        assert_eq!((grid.width(), grid.height()), (2, 3));
        assert_eq!(grid[Pos::new(2, 1)], b'f');
    }

    #[test]
    fn pos_usize_helpers() {
        let pos = Pos::new(2, 5);

        assert_eq!((pos.row_usize(), pos.col_usize()), (2, 5));
    }

    #[test]
    fn ray_between_points_from_to() {
        let from = Pos::new(1, 4);
        let to = Pos::new(3, 1);

        assert_eq!(Ray::between(from, to), Ray(Pos::new(2, -3)));
    }

    #[test]
    fn ray_rotate_quarter_turns() {
        let up = Ray(Pos::new(-1, 0));
        let right = Ray(Pos::new(0, 1));

        assert_eq!(up.rotate(Rotation::Clockwise), right);
        assert_eq!(right.rotate(Rotation::CounterClockwise), up);
    }

    #[test]
    fn ray_rotate_four_times_is_identity() {
        let ray = Ray(Pos::new(4, 2));
        let mut rotated = ray;
        for _ in 0..4 {
            rotated = rotated.rotate(Rotation::Clockwise);
        }

        assert_eq!(rotated, ray);
    }

    #[test]
    fn sub_gives_directed_offset() {
        let a = Pos::new(1, 4);
        let b = Pos::new(3, 1);

        assert_eq!(b - a, Pos::new(2, -3));
        assert_eq!(a - b, Pos::new(-2, 3));
    }

    #[test]
    fn rejects_ragged_rows() {
        let result: Result<Grid<u8>, _> = "ab\nc\n".parse();

        assert_eq!(result, Err(ParseGridError::Ragged { row: 1 }));
    }

    #[test]
    fn get_out_of_bounds_is_none() {
        let grid: Grid<u8> = SAMPLE.parse().unwrap();

        assert_eq!(grid.get(Pos::new(-1, 0)), None);
        assert_eq!(grid.get(Pos::new(0, 2)), None);
    }

    #[test]
    fn find_returns_pos() {
        let grid: Grid<u8> = SAMPLE.parse().unwrap();

        assert_eq!(grid.find(&b'd'), Some(Pos::new(1, 1)));
    }

    #[test]
    fn corner_neighbors_stay_in_bounds() {
        let grid: Grid<u8> = SAMPLE.parse().unwrap();
        let corner = Pos::new(0, 0);

        assert_eq!(grid.neighbors(corner, Connectivity::Orthogonal).count(), 2);
        assert_eq!(
            grid.neighbors(corner, Connectivity::WithDiagonals).count(),
            3
        );
    }
}
