use std::fmt::Display;

use common::Vec2D;
use const_combinations::IterExt;
use ndarray::Array2;
use rustc_hash::FxHashSet;

type Parsed = Array2<GroundState>;
type Solution = u64;

#[repr(u8)]
#[derive(Default, Debug, PartialEq, PartialOrd, Ord, Eq, Clone, Copy)]
pub enum GroundState {
    #[default]
    Empty = 0,
    Tree = 1,
}

impl GroundState {
    fn is_tree(&self) -> bool {
        matches!(self, GroundState::Tree)
    }

    fn from_char(by: u8) -> Self {
        if (by & 1) == 0 {
            Self::Empty
        } else {
            Self::Tree
        }
    }
}

impl Display for GroundState {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}",
            match self {
                GroundState::Tree => '#',
                GroundState::Empty => '.',
            }
        )
    }
}

pub fn parse(input: &str) -> Parsed {
    let lines = input.lines().collect::<Vec<_>>();
    let y_max = lines.len();
    let x_max = lines.first().unwrap().len();
    let mut arr = Array2::default((y_max, x_max));
    for (y, line) in lines.iter().enumerate() {
        for (x, by) in line.bytes().enumerate() {
            arr[(y, x)] = GroundState::from_char(by);
        }
    }
    arr
}

pub fn part1(parsed: &Parsed) -> Solution {
    assert_eq!(parsed.strides()[1], 1);
    let mut count = 0;
    for (y, row) in parsed.rows().into_iter().enumerate() {
        for [a, b] in row
            .iter()
            .enumerate()
            .filter_map(|(i, &x)| (x == GroundState::Tree).then_some(i))
            .combinations()
        {
            // const_combinations always emits these in order, but this is not promised anywhere in
            // their docs,
            debug_assert!(a < b);

            let distance = b - a;

            if let Some(true) = parsed.get((y + distance, b)).map(|x| x.is_tree())
                && let Some(true) = parsed.get((y + distance, a)).map(|x| x.is_tree())
            {
                count += 1;
            }
        }
    }
    count
}

pub fn part2(parsed: &Parsed) -> Solution {
    assert_eq!(parsed.strides()[1], 1);
    let mut seen = 0;
    // let mut seen = FxHashSet::default();
    for [a, b] in parsed
        .indexed_iter()
        .filter_map(|(i, &x)| (x == GroundState::Tree).then_some(i))
        .combinations()
    {
        // See above
        debug_assert!(a < b);

        let a = Vec2D::from(a).signed();
        let b = Vec2D::from(b).signed();
        let ab = b - a;
        let bc = ab.rotate_right();

        if bc.x >= 0 {
            // SAFETY: bc is positive (see the debug_asserts above), so any additions to b and a are positive
            let c = unsafe { (b + bc).unsigned().unwrap_unchecked() };
            let d = unsafe { (a + bc).unsigned().unwrap_unchecked() };

            if let Some(true) = parsed.get(c).map(|x| x.is_tree())
                && let Some(true) = parsed.get(d).map(|x| x.is_tree())
            {
                seen += 1;
            }
        }
    }

    seen
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

// #[cfg(test)]
// mod tests {
//     use super::*;
//
//     const INPUT: &str = todo!();
//
//     const P1_SOLUTION: Solution = todo!();
//     const P2_SOLUTION: Solution = todo!();
//
//     #[test]
//     fn test_part1() {
//         assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
//     }
//     #[test]
//     fn test_part2() {
//         assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
//     }
// }
