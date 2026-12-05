use itertools::Itertools;

type Parsed = Vec<Vec<Option<Colour>>>;
type Solution = u64;

#[repr(u8)]
#[derive(Debug, PartialEq, PartialOrd, Ord, Eq, Clone, Copy)]
pub enum Colour {
    Red,
    Orange,
    Yellow,
    Green,
    Blue,
    Violet,
}

impl Colour {
    fn from_u8(by: u8) -> Option<Self> {
        match by {
            b'r' => Some(Colour::Red),
            b'o' => Some(Colour::Orange),
            b'y' => Some(Colour::Yellow),
            b'g' => Some(Colour::Green),
            b'b' => Some(Colour::Blue),
            b'v' => Some(Colour::Violet),
            b'?' => None,
            _ => {
                #[cfg(not(feature = "dubious_soundness"))]
                {
                    unreachable!();
                }
                #[cfg(feature = "dubious_soundness")]
                unsafe {
                    use std::hint::unreachable_unchecked;
                    unreachable_unchecked();
                }
            }
        }
    }
}

pub fn parse(input: &str) -> Parsed {
    input
        .lines()
        .map(|line| line.bytes().map(Colour::from_u8).collect())
        .collect()
}

fn shortest_period(barcode: &[Option<Colour>]) -> usize {
    // technically the lower bound here is the number of distinct colours in barcode (potentially up
    // to 6), not 1. computing that is more expensive than just checking 1..6
    // for a given length l
    'l: for l in 1..barcode.len() {
        // for each position in the proposed instruction set
        for j in 0..l {
            // each item in barcode where ix % l == j must be the same or ? (None)
            if !barcode[j..]
                .iter()
                .step_by(l)
                .filter_map(|ch| *ch)
                .all_equal()
            {
                continue 'l;
            }
        }
        return l;
    }
    // if we haven't found one yet, the answer is the upper bound
    barcode.len() 
}

pub fn part1(barcodes: &Parsed) -> Solution {
    barcodes.iter().map(|x| shortest_period(x)).sum::<usize>() as u64
}

pub fn part2(barcodes: &Parsed) -> Solution {
    let barcode = barcodes.join(&[][..]);
    shortest_period(&barcode) as u64
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    const P1_INPUT: &str = "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???
";
    const P1_SOLUTION: Solution = 16;

    const P2_INPUT: &str = "rro??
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
?r??v?r
";

    const P2_SOLUTION: Solution = 16;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(P1_INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(P2_INPUT)), P2_SOLUTION);
    }
}
