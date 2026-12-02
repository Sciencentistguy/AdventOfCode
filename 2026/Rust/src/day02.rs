use common::{count_bytes, dup};
use std::simd::prelude::*;

type Parsed = Vec<Waypoint>;
type Solution = u64;
type Sv = Simd<u8, LANES>;

#[repr(u8)]
#[derive(Debug, PartialEq, PartialOrd, Ord, Eq, Clone, Copy)]
pub enum Waypoint {
    Red,
    Orange,
    Yellow,
    Green,
    Blue,
    Violet,
}

const CYCLE_COUNT: usize = b"roygbv".len();
const LANES: usize = 32;

impl Waypoint {
    fn distance(&self, next: Waypoint) -> usize {
        if *self == next {
            CYCLE_COUNT
        } else if *self > next {
            CYCLE_COUNT - *self as usize + next as usize
        } else {
            next as usize - *self as usize
        }
    }

    fn next_best(&self, counts: &[usize; 6]) -> Option<usize> {
        let mut next = if *self == Waypoint::Red {
            counts.len() - 1
        } else {
            *self as usize - 1
        };
        while next != *self as usize {
            if counts[next] > 0 {
                return Some(next);
            }
            next = if next == 0 {
                counts.len() - 1
            } else {
                next - 1
            };
        }
        None
    }
}

impl From<usize> for Waypoint {
    fn from(value: usize) -> Self {
        match value {
            0 => Waypoint::Red,
            1 => Waypoint::Orange,
            2 => Waypoint::Yellow,
            3 => Waypoint::Green,
            4 => Waypoint::Blue,
            5 => Waypoint::Violet,
            _ => unreachable!(),
        }
    }
}

impl From<u8> for Waypoint {
    fn from(c: u8) -> Self {
        const LUT: u64 = 0x0400_3005_0200_0100;
        let h = (c ^ (c >> 3)) & 0xF;
        // SAFETY: any input byte maps to one in the range 0..5, so this transmute is sound
        unsafe { std::mem::transmute::<_, Waypoint>(((LUT >> (h as u32 * 4)) & 0xF) as u8) }
    }
}

/// Maps 32 bytes at once: r,o,y,g,b,v -> 0..=5, anything else -> 0xFF.
#[cfg(target_feature = "avx2")]
#[inline]
pub fn colour_index_x32(c: Sv) -> Sv {
    // I gazed into the a̶b̶y̶s̶s̶ LLM, and what gazed back horrified me
    const LUT: Sv = Sv::from_array(dup([
        0xFF, 0xFF, 1, 0xFF, 0xFF, 0xFF, 2, 0xFF, 5, 0xFF, 0xFF, 3, 0, 0xFF, 4, 0xFF,
    ]));

    let h = (c ^ (c >> Sv::splat(3))) & Sv::splat(0x0F);
    // SAFETY: guarded by cfg(target_feature = "avx2"); idx < 16 so no lane-crossing needed.
    unsafe { std::arch::x86_64::_mm256_shuffle_epi8(LUT.into(), h.into()).into() }
}

#[cfg(target_feature = "avx2")]
pub fn parse(input: &str) -> Parsed {
    let mut buf = input.as_bytes().to_owned();
    let (chunks, tail) = buf.as_chunks_mut::<LANES>();
    for ch in chunks {
        *ch = colour_index_x32(Sv::from_array(*ch)).to_array();
    }
    if !tail.is_empty() {
        let tmp = Sv::load_or_default(tail);
        let out = colour_index_x32(tmp);
        let len = tail.len();
        tail.copy_from_slice(&out.to_array()[..len]);
    }

    // Only if the input is malformed
    debug_assert!(!buf.iter().any(|x| !(0..6).contains(x)));

    // SAFETY: See the assert above, the only bytes in the vector are 0..6
    let (ptr, length, capacity) = buf.into_raw_parts();
    unsafe { Vec::from_raw_parts(ptr.cast(), length, capacity) }
}

#[cfg(not(target_feature = "avx2"))]
pub fn parse(input: &str) -> Parsed {
    input.trim().bytes().map(Waypoint::from).collect_vec()
}

/// Number of i where v[i+1] <= v[i] (steps that wrap round, or stay put).
fn count_wraps(v: &[u8]) -> usize {
    const ONE: Sv = Sv::splat(1);
    const ZERO: Sv = Sv::splat(0);

    if v.len() < 2 {
        return 0;
    }

    let prev = &v[..v.len() - 1];
    let next = &v[1..];

    let mut total = 0;
    // 255 vectors per block so the u8 lane counters can't overflow
    for (p, n) in prev.chunks(LANES * 255).zip(next.chunks(LANES * 255)) {
        let (pv, pr) = p.as_chunks::<LANES>();
        let (nv, nr) = n.as_chunks::<LANES>();
        let mut acc = ZERO;
        for (a, b) in pv.iter().zip(nv) {
            acc += (Sv::from_array(*b).simd_le(Sv::from_array(*a))).select(ONE, ZERO);
        }
        total += acc.cast::<u16>().reduce_sum() as usize;
        total += pr.iter().zip(nr).filter(|(a, b)| b <= a).count();
    }
    total
}

pub fn part1(parsed: &Parsed) -> Solution {
    // SAFETY: Waypoint is repr(u8).
    let data = unsafe { std::slice::from_raw_parts(parsed.as_ptr().cast::<u8>(), parsed.len()) };

    let (Some(&first), Some(&last)) = (parsed.first(), parsed.last()) else {
        return 0;
    };
    let wraps = (first <= Waypoint::Red) as usize + count_wraps(data);
    (last as isize - Waypoint::Red as u8 as isize + (CYCLE_COUNT * wraps) as isize) as u64
}

// sort the input such that: equal letters are together, then the next is
pub fn part2(parsed: &Parsed) -> Solution {
    // SAFETY: Waypoint is repr(u8).
    let data = unsafe { std::slice::from_raw_parts(parsed.as_ptr().cast::<u8>(), parsed.len()) };
    let mut counts = count_bytes::<CYCLE_COUNT>(data);

    let mut ret = 0;

    let mut current = Waypoint::Red;
    let mut next = Some(0);
    while let Some(val) = next {
        if current as usize != val {
            ret += current.distance(val.into());
            ret += CYCLE_COUNT * (counts[val] - 1);
        } else {
            ret += CYCLE_COUNT * counts[current as usize];
        }

        counts[val] = 0;
        current = val.into();
        next = current.next_best(&counts);
    }

    ret as u64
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
        assert_eq!(Waypoint::Red.distance(Waypoint::Red), 6);
        assert_eq!(Waypoint::Red.distance(Waypoint::Orange), 1);
    }

    #[test]
    fn test_parse() {
        const EXPECTED: [Waypoint; 6] = [
            Waypoint::Red,
            Waypoint::Orange,
            Waypoint::Yellow,
            Waypoint::Green,
            Waypoint::Blue,
            Waypoint::Violet,
        ];
        assert_eq!(&EXPECTED, parse("roygbv").as_slice());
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
