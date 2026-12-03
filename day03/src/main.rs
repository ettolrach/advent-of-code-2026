type Coord = [usize; 2];

fn gen_diagonals(length: usize) -> impl IntoIterator<Item = Coord> {
    (1..=length)
        .map(move |width| [width, length - width])
}

fn rotate([dx, dy]: [isize; 2]) -> [isize; 2] {
    [-dy, dx]
}

struct Grid {
    letters: Vec<char>,
    width: usize,
    height: usize,
}

impl Grid {
    fn from_2d(lines: Vec<Vec<char>>) -> Self {
        // We assume AoC has good input.
        let width = lines[0].len();
        let letters: Vec<char> = lines.into_iter().flatten().collect();
        let height = letters.len() / width;
        Self {
            letters,
            width,
            height,
        }
    }

    /// Get the coordinate representation of an index.
    fn get_coord(&self, index: usize) -> Coord {
        [index % self.width, index / self.width]
    }

    /// Get the index which a coordinate represents.
    fn get_index(&self, [x, y]: Coord) -> usize {
        x + self.width * y
    }

    /// Check if a coordinate is in bounds.
    fn in_bounds(&self, [a, b]: [isize; 2]) -> bool {
        a >= 0 && b >= 0 && a < self.width as isize && b < self.height as isize
    }

    /// Adds a vector to an index, returning [`Option::None`] if the vector takes the index
    /// out-of-bounds.
    fn index_plus_vector(&self, index: usize, vector: [isize; 2]) -> Option<usize> {
        let [x, y] = self.get_coord(index);
        let new_coord = [x as isize + vector[0], y as isize + vector[1]];
        if self.in_bounds(new_coord) {
            Some(self.get_index(new_coord.map(|i| i as usize)))
        } else {
            None
        }
    }

    fn squares_count_1(&self, at: Coord) -> usize {
        let at_index = self.get_index(at);
        if self.letters[at_index] != '#' {
            return 0;
        }
        (1..(isize::try_from(self.width).unwrap()))
            .filter(|&width| {
                let Some(upper_right) = self.index_plus_vector(at_index, [width, 0]) else {
                    return false
                };
                let Some(lower_left) = self.index_plus_vector(at_index, [0, width]) else {
                    return false
                };
                let Some(lower_right) = self.index_plus_vector(at_index, [width, width]) else {
                    return false
                };
                [upper_right, lower_left, lower_right].into_iter().all(|index| self.letters[index] == '#')
            })
            .count()
    }

    fn squares_count_2(&self, at: Coord) -> usize {
        let at_index = self.get_index(at);
        if self.letters[at_index] != '#' {
            return 0;
        }
        (1..((self.width)))
            .flat_map(gen_diagonals)
            .filter(|vector| {
                let vector = vector.map(|n| isize::try_from(n).unwrap());
                let Some(upper_right) = self.index_plus_vector(at_index, vector) else {
                    return false
                };
                let rotated = rotate(vector);
                let Some(lower_left) = self.index_plus_vector(at_index, rotated) else {
                    return false
                };
                let opposite = [vector[0] + rotated[0], vector[1] + rotated[1]];
                let Some(lower_right) = self.index_plus_vector(at_index, opposite) else {
                    return false;
                };
                [upper_right, lower_left, lower_right].into_iter().all(|index| self.letters[index] == '#')
            })
            .count()
        }
}

fn count_squares(g: &Grid, mut f: impl FnMut(&Grid, Coord) -> usize) -> usize {
    (0..(g.width - 1))
        .flat_map(|col| std::iter::repeat(col).zip(0..(g.height - 1)))
        .map(|(x, y)| [x, y])
        .map(|coord| f(g, coord))
        .sum()

}

fn main() {
    let lines: Vec<Vec<char>> = std::io::stdin().lines().map(|line| line.unwrap().chars().collect()).collect();
    if lines.len() < 1 {
        panic!("unexpected EOF");
    }
    let grid = Grid::from_2d(lines);
    let p1 = count_squares(&grid, Grid::squares_count_1);
    let p2 = count_squares(&grid, Grid::squares_count_2);
    println!("{p1}");
    println!("{p2}");
}
