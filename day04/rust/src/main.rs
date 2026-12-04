#[derive(Debug, Clone, Copy)]
enum Colour {
    Legible(char),
    Illegible,
}

impl Colour {
    fn is_legible(&self) -> bool {
        matches!(self, &Colour::Legible(..))
    }
    fn is_illegible(&self) -> bool {
        matches!(self, &Colour::Illegible)
    }
}

impl From<char> for Colour {
    fn from(value: char) -> Self {
        if value == '?' {
            Colour::Illegible
        } else {
            Colour::Legible(value)
        }
    }
}

impl PartialEq for Colour {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Colour::Illegible, _) | (_, Colour::Illegible) => true,
            (Colour::Legible(a), Colour::Legible(b)) => a == b,
        }
    }
}

#[derive(Debug)]
struct CheckingChunk(Vec<Colour>);

impl CheckingChunk {
    fn update(&mut self, new_info: &[Colour]) {
        if self.0.len() != new_info.len() || self.0.iter().all(Colour::is_legible) {
            return;
        }
        for i in 0..self.0.len() {
            if self.0[i].is_illegible() && new_info[i].is_legible() {
                self.0[i] = new_info[i];
            }
        }
    }
}

impl From<&[Colour]> for CheckingChunk {
    fn from(value: &[Colour]) -> Self {
        CheckingChunk(value.to_vec())
    }
}

fn colour_chunk_eq(a: &CheckingChunk, b: &[Colour]) -> bool {
    if a.0.len() < b.len() {
        return false;
    }
    a.0.iter().zip(b).all(|(lhs, rhs)| lhs == rhs)
}

fn count_instructions(barcode: &[Colour]) -> usize {
    if barcode.len() == 1 || barcode.iter().all(Colour::is_illegible) {
        return 1;
    }
    'outer: for i in 1..barcode.len() {
        let mut iter = barcode.chunks(i);
        let mut checking_chunk = CheckingChunk::from(iter.next().expect("unexpected eof"));
        while let Some(chunk) = iter.next() {
            if !colour_chunk_eq(&checking_chunk, chunk) {
                continue 'outer;
            }
            checking_chunk.update(chunk);
        }
        return i;
    }
    barcode.len()
}

fn main() {
    let barcodes: Vec<Vec<Colour>> = std::io::stdin()
        .lines()
        .map(|res| {
            res.expect("unexpected eof")
                .chars()
                .map(From::from)
                .collect()
        })
        .collect();

    let p1: usize = barcodes
        .iter()
        .map(|barcode| count_instructions(barcode.as_slice()))
        .sum();

    let p2 = count_instructions(
        barcodes
            .into_iter()
            .flatten()
            .collect::<Vec<Colour>>()
            .as_slice(),
    );
    println!("{p1}");
    println!("{p2}");
}

#[cfg(test)]
mod tests {
    use super::*;

    const PART_1_EXAMPLE: &str = "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???";

    const PART_1_EXPECTED_INSTRUCTIONS: [usize; 6] = [3, 2, 5, 4, 1, 1];

    const PART_2_EXAMPLE: &str = "rro??
?g
?g???
??r?????
??g?
??
yy?v?o
???v
b?g??
?y??v?or
????r?o
??
?????
?r??v?r";

    const PART_2_EXPECTED_INSTRUCTIONS: usize = 16;

    #[test]
    fn example1() {
        let barcodes: Vec<Vec<Colour>> = PART_1_EXAMPLE
            .split('\n')
            .map(|res| res.chars().map(From::from).collect())
            .collect();
        for (expected, actual) in std::iter::zip(
            PART_1_EXPECTED_INSTRUCTIONS,
            barcodes
                .iter()
                .map(|barcode| count_instructions(barcode.as_slice())),
        ) {
            assert_eq!(expected, actual);
        }
    }

    #[test]
    fn example2() {
        let barcode: Vec<Colour> = PART_2_EXAMPLE
            .split('\n')
            .collect::<String>()
            .chars()
            .map(From::from)
            .collect();
        assert_eq!(PART_2_EXPECTED_INSTRUCTIONS, count_instructions(&barcode));
    }
}
