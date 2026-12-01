use common::{array_range, parse_asciinum_fast};
use itertools::Itertools;

type Parsed = ([usize; 1000], usize);
type Solution = u64;

pub fn parse(input: &str) -> Parsed {
    // layout is 3-digit numbers, followed by \n
    // or, for the test input, 2 digits

    #[cfg(not(test))]
    const NUM_DIGITS: usize = 3;
    #[cfg(test)]
    const NUM_DIGITS: usize = 2;

    let input = input.as_bytes();

    let mut v = [0; 1000];

    for line in input.as_chunks::<{ NUM_DIGITS + 1 }>().0 {
        let num = &line[0..NUM_DIGITS];
        let i: usize = parse_asciinum_fast(num);
        v[i] += 1;
    }

    let mut ixs = const { array_range::<1000>(0) };
    ixs.sort_unstable_by(|a, b| v[*b].cmp(&v[*a]));

    let x = ixs.iter().find_position(|ix| v[**ix] == 0);
    #[cfg(not(feature = "dubious_soundness"))]
    let x = x.unwrap().0;
    #[cfg(feature = "dubious_soundness")]
    let x = unsafe { x.unwrap_unchecked() }.0;

    (ixs, x)
}

pub fn part1((parsed, _): &Parsed) -> Solution {
    parsed[..3].iter().product::<usize>() as u64
}

pub fn part2((parsed, i): &Parsed) -> Solution {
    // In part1, the offset is statically known (3 into an array of size 1000).
    // Here, the compiler needs a bit of convicning to apply the same optimisations
    #[cfg(feature = "dubious_soundness")]
    unsafe {
        use std::hint::assert_unchecked;

        // SAFETY: `i` is from `.find_position().unwrap()`, which would have panicked if it was
        // outside the bounds of `parsed`
        assert_unchecked(*i < 1000);
        // SAFETY: this one is less clear-cut, but the problem would be malformed if there were
        // fewer than 3 different numbers in the input
        assert_unchecked(*i >= 3);
    }
    parsed[i - 3..*i].iter().product::<usize>() as u64
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    const INPUT: &str = "57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76
";

    const P1_SOLUTION: Solution = 186276;
    const P2_SOLUTION: Solution = 193050;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
    }
}
