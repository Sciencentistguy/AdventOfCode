use std::{hint::assert_unchecked, num::NonZeroU8};

use arrayvec::ArrayVec;
use itertools::Itertools;
use rustc_hash::FxHashSet;

type Parsed = ArrayVec<Button, 16>;
type Solution = u32;

#[derive(Debug)]
pub enum Button {
    AppendNum(u8),
    MulNum(u8),
    DivNum(NonZeroU8),
    ReplaceNum { from: u8, to: u8 },
    Octal,
    Backspace,
}

impl Button {
    fn new(s: &[u8]) -> Self {
        match s[1] {
            b'*' => Self::MulNum(s[2] - b'0'),
            b'/' => Self::DivNum(NonZeroU8::try_from(s[2] - b'0').unwrap()),
            b'o' => Self::Octal,
            b'b' => Self::Backspace,
            b'0'..=b'9' => match s[2] {
                b']' => Self::AppendNum(s[1] - b'0'),
                b'-' => Self::ReplaceNum {
                    from: s[1] - b'0',
                    to: s[4] - b'0',
                },
                _ => unreachable!(),
            },
            _ => unreachable!(),
        }
    }
    const fn token_length(&self) -> usize {
        match self {
            Self::AppendNum(_) => 3,
            Self::MulNum(_) => 4,
            Self::DivNum(_) => 4,
            Self::Backspace => 6,
            Self::Octal => 5,
            Self::ReplaceNum { from: _, to: _ } => 6,
        }
    }
    fn apply(&self, display: u32) -> u32 {
        let next = match self {
            Self::AppendNum(x) => (display * 10) + *x as u32,
            Self::MulNum(x) => display * *x as u32,
            Self::DivNum(x) => display / x.get() as u32,
            Self::Backspace => display / 10,
            Self::Octal => {
                let mut i = 1;
                let mut old = display;
                let mut new = 0;
                while old > 0 {
                    new += (old % 8) * i;
                    i *= 10;
                    old /= 8;
                }
                new
            }
            Self::ReplaceNum { from, to } => {
                if display == 0 {
                    *to as u32
                } else {
                    let mut new = 0;
                    let mut old = display;
                    let mut i = 1;
                    while old != 0 {
                        let mut next_digit = old % 10;
                        if next_digit == *from as u32 {
                            next_digit = *to as u32;
                        }
                        new += next_digit * i;
                        old /= 10;
                        i *= 10;
                    }
                    new
                }
            }
        };
        if next > 9999 { display } else { next }
    }
}

pub fn parse(input: &str) -> Parsed {
    let mut input = input.as_bytes();
    let mut out = Parsed::new();

    // The first char is always a '['
    debug_assert_eq!(input[0], b'[');

    while !input.is_empty() {
        let next = Button::new(input);
        let len = next.token_length() + 1;
        let len = input.len().min(len);
        input = &input[len..];
        out.push(next);
    }

    out
}

pub fn part1(buttons: &Parsed) -> Solution {
    // TODO: turn this into a depth-limited BFS based on the algorithm from part2
    let mut seen = FxHashSet::default();
    for v in std::iter::repeat_n(buttons, 3).multi_cartesian_product() {
        let mut n = 0;
        n = v[0].apply(n);
        seen.insert(n);
        n = v[1].apply(n);
        seen.insert(n);
        n = v[2].apply(n);
        seen.insert(n);
    }
    seen.iter().sum()
}

pub fn part2(buttons: &Parsed) -> Solution {
    let mut total = 0;
    let mut seen = [false; 10000];
    let mut stack = Vec::with_capacity(10000);
    stack.push(0);
    seen[0] = true;
    while let Some(prev) = stack.pop() {
        for button in buttons {
            let next = button.apply(prev);
            // SAFETY: apply can only return a value higher than this if one is passed in, and given
            // that every number that gets here is the output of apply, starting at 0, that's
            // impossible
            unsafe {
                assert_unchecked(next < 10000);
            }
            if !seen[next as usize] {
                seen[next as usize] = true;
                total += next;
                stack.push(next);
            }
        }
    }

    // dbg!(stack.capacity());
    total
    // seen.iter()
    //     .enumerate()
    //     .filter_map(|(i, seen)| seen.then_some(i as u32))
    //     .sum()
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
    fn test_apply() {
        assert_eq!(1255, Button::ReplaceNum { from: 4, to: 5 }.apply(1245));
        assert_eq!(111, Button::ReplaceNum { from: 0, to: 1 }.apply(101));
        assert_eq!(1, Button::ReplaceNum { from: 0, to: 1 }.apply(0));
        assert_eq!(10, Button::Octal.apply(8));
        assert_eq!(144, Button::Octal.apply(100));
        assert_eq!(0, Button::Backspace.apply(0));
        assert_eq!(0, Button::Backspace.apply(9));
        assert_eq!(1, Button::Backspace.apply(19));

        assert_eq!(6000, Button::MulNum(2).apply(6000)); // reject changes > 9999
        assert_eq!(
            99,
            Button::AppendNum(9).apply(Button::AppendNum(9).apply(0))
        );
    }

    const INPUT: &str = "[9] [*9] [/2] [1->9] [oct] [bksp]";

    const P1_SOLUTION: Solution = 4268;
    const P2_SOLUTION: Solution = 35332647;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
    }
}
