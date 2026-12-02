use std::hint::unreachable_unchecked;

use bstr::ByteSlice;
use itertools::Itertools;

type Parsed<'a> = &'a [u8];
type Solution = u64;

pub fn parse(input: &str) -> Parsed {
    input.trim().as_bytes()
}

// map is b"roygbv" repeated infinitely
// task is, given two letters, the distance (potentially past the end of one block) between the two
// i.e. rr would be 6, ro would be 1
fn get_distance(start: u8, destination: u8) -> usize {
    const MAP: &[u8] = b"roygbvroygbv";
    let start_offset = MAP.iter().find_position(|x| **x == start).unwrap().0;
    &MAP[start_offset + 1..]
        .iter()
        .find_position(|x| **x == destination)
        .unwrap()
        .0
        + 1
}

fn get_distance_fast(start: u8, destination: u8) -> usize {
    match (start, destination) {
        (b'r', b'r') => 6,
        (b'r', b'o') => 1,
        (b'r', b'y') => 2,
        (b'r', b'g') => 3,
        (b'r', b'b') => 4,
        (b'r', b'v') => 5,

        (b'v', b'v') => 6,
        (b'v', b'r') => 1,
        (b'v', b'o') => 2,
        (b'v', b'y') => 3,
        (b'v', b'g') => 4,
        (b'v', b'b') => 5,

        (b'b', b'b') => 6,
        (b'b', b'v') => 1,
        (b'b', b'r') => 2,
        (b'b', b'o') => 3,
        (b'b', b'y') => 4,
        (b'b', b'g') => 5,

        (b'g', b'g') => 6,
        (b'g', b'b') => 1,
        (b'g', b'v') => 2,
        (b'g', b'r') => 3,
        (b'g', b'o') => 4,
        (b'g', b'y') => 5,

        (b'y', b'y') => 6,
        (b'y', b'g') => 1,
        (b'y', b'b') => 2,
        (b'y', b'v') => 3,
        (b'y', b'r') => 4,
        (b'y', b'o') => 5,

        (b'o', b'o') => 6,
        (b'o', b'y') => 1,
        (b'o', b'g') => 2,
        (b'o', b'b') => 3,
        (b'o', b'v') => 4,
        (b'o', b'r') => 5,

        _ => unsafe { unreachable_unchecked() },
    }
}

pub fn part1(parsed: &Parsed) -> Solution {
    parsed
        .iter()
        .fold((0, b'r'), |(acc, last), next| {
            (acc + get_distance_fast(last, *next), *next)
        })
        .0 as u64
}

// sort the input such that: equal letters are together, then the next is
pub fn part2(parsed: &Parsed) -> Solution {
    let mut parsed = parsed.to_vec();
    parsed.sort_unstable_by(|a, b| {
        if a == b {
            std::cmp::Ordering::Equal
        }
        //otherwise, distance from r is what matters
        else {
            get_distance_fast(b'r', *b).cmp(&get_distance_fast(b'r', *a))
        }
    });
    part1(&parsed.as_ref())
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_distance() {
        assert_eq!(get_distance(b'r', b'r'), 6);
        assert_eq!(get_distance(b'r', b'o'), 1);
    }

    const P1_INPUT_1: &str = "obbvb";
    const P1_INPUT_2: &str = "roygbv";
    const P1_INPUT_3: &str = "vbgyor";
    const P1_INPUT_4: &str = "vvvvvv";

    const P1_SOLUTION_1: Solution = 16;
    const P1_SOLUTION_2: Solution = 11;
    const P1_SOLUTION_3: Solution = 30;
    const P1_SOLUTION_4: Solution = 35;

    const P2_INPUT_1: &str = "rybryb";
    const P2_INPUT_2: &str = "vrvbvg";
    const P2_INPUT_3: &str = "groovyyoyo";
    const P2_INPUT_4: &str = "roygbvroygbvroygbv";

    const P2_SOLUTION_1: Solution = 32;
    const P2_SOLUTION_2: Solution = 33;
    const P2_SOLUTION_3: Solution = 55;
    const P2_SOLUTION_4: Solution = 103;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(P1_INPUT_1)), P1_SOLUTION_1);
        assert_eq!(part1(&parse(P1_INPUT_2)), P1_SOLUTION_2);
        assert_eq!(part1(&parse(P1_INPUT_3)), P1_SOLUTION_3);
        assert_eq!(part1(&parse(P1_INPUT_4)), P1_SOLUTION_4);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(P2_INPUT_1)), P2_SOLUTION_1);
        assert_eq!(part2(&parse(P2_INPUT_2)), P2_SOLUTION_2);
        assert_eq!(part2(&parse(P2_INPUT_3)), P2_SOLUTION_3);
        assert_eq!(part2(&parse(P2_INPUT_4)), P2_SOLUTION_4);
    }
}
