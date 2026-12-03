use std::{collections::HashSet, fmt::Display};

use common::Vec2D;
use itertools::Itertools;
use ndarray::Array2;

type Parsed = Array2<GroundState>;
type Solution = u64;

#[derive(Default, Debug, PartialEq, PartialOrd, Ord, Eq, Clone, Copy)]
pub enum GroundState {
    #[default]
    Empty,
    Tree,
}

impl GroundState {
    fn is_tree(&self) -> bool {
        matches!(self, GroundState::Tree)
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
    let mut arr = Array2::default((x_max, y_max));
    for (y, line) in lines.iter().enumerate() {
        for (x, by) in line.bytes().enumerate() {
            arr[(x, y)] = match by {
                b'#' => GroundState::Tree,
                b'.' => GroundState::Empty,
                _ => unreachable!("{}", by),
            };
        }
    }
    arr
}

pub fn part1(parsed: &Parsed) -> Solution {
    let mut count = 0;
    for (y, row) in parsed.rows().into_iter().enumerate() {
        for comb in row
            .iter()
            .enumerate()
            .filter(|(_, x)| **x == GroundState::Tree)
            .combinations(2)
        {
            let x1 = comb[0].0;
            let x2 = comb[1].0;
            let leftmost = x1.min(x2);
            let rightmost = x1.max(x2);
            let distance = rightmost - leftmost;

            assert!(parsed[(y, x1)].is_tree());
            assert!(parsed[(y, x2)].is_tree());
            if let Some(true) = parsed.get((y + distance, x1)).map(|x| x.is_tree())
                && let Some(true) = parsed.get((y + distance, x2)).map(|x| x.is_tree())
            {
                count += 1;
            }
        }
    }
    count
}

pub fn part2(parsed: &Parsed) -> Solution {
    let mut seen = HashSet::new();
    for comb in parsed
        .indexed_iter()
        .filter(|x| x.1.is_tree())
        .combinations(2)
    {
        let a = Vec2D::from(comb[0].0);
        let b = Vec2D::from(comb[1].0);
        let mut dist = a.signed_sub(b);
        dist.rotate_right();

        for (c, d) in [
            (a.signed() + dist, b.signed() + dist),
            (a.signed() - dist, b.signed() - dist),
        ] {
            if let Some(c) = c.unsigned()
                && let Some(d) = d.unsigned()
                && let Some(true) = parsed.get(c).map(|x| x.is_tree())
                && let Some(true) = parsed.get(d).map(|x| x.is_tree())
            {
                let mut v = [a, b, c, d];
                v.sort_unstable();
                seen.insert(v);
            }
        }
    }

    seen.len() as u64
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
