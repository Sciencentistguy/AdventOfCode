use bstr::ByteSlice;
use itertools::Itertools;
use rustc_hash::FxHashSet;

type Parsed = Vec<Button>;
type Solution = u64;

#[derive(Debug)]
pub enum Button {
    AppendNum(u8),
    MulNum(u8),
    DivNum(u8),
    ReplaceNum { from: u8, to: u8 },
    Octal,
    Backspace,
}

impl Button {
    fn new(s: &str) -> Self {
        let s = s.as_bytes();
        // The first char is always a '['
        debug_assert_eq!(s[0], b'[');

        match s[1] {
            b'*' => Self::MulNum(s[2] - b'0'),
            b'/' => Self::DivNum(s[2] - b'0'),
            b'o' => Self::Octal,
            b'b' => Self::Backspace,
            b'0'..=b'9' => match s[2] {
                b']' => Self::AppendNum(s[1] - b'0'),
                b'-' => Self::ReplaceNum {
                    from: s[1] - b'0',
                    to: s[4] - b'0',
                },
                _ => unreachable!("inside 0-9: {}", s.as_bstr()),
            },
            _ => unreachable!("{}", s.as_bstr()),
        }
    }
    fn apply(&self, display: u64) -> u64 {
        let next = match self {
            Self::AppendNum(x) => (display * 10) + *x as u64,
            Self::MulNum(x) => display * *x as u64,
            Self::DivNum(x) => display / *x as u64,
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
                    *to as u64
                } else {
                    let mut new = 0;
                    let mut old = display;
                    let mut i = 1;
                    while old != 0 {
                        let mut next_digit = old % 10;
                        if next_digit == *from as u64 {
                            next_digit = *to as u64;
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
    input.split_ascii_whitespace().map(Button::new).collect()
}

pub fn part1(buttons: &Parsed) -> Solution {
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
    let mut seen = FxHashSet::default();
    seen.reserve(10000);
    let mut stack = vec![0];
    while let Some(prev) = stack.pop() {
        if !seen.insert(prev) {
            continue;
        }

        for button in buttons {
            let next = button.apply(prev);
            if !seen.contains(&next) {
                stack.push(next);
            }
        }
    }

    seen.iter().sum()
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
