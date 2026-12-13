use std::range::RangeInclusive;

use nom::{
    Parser,
    branch::alt,
    bytes::complete::tag,
    character::complete::{char, space1},
    combinator::opt,
};

type Parsed = Vec<Instruction>;
type Solution = i64;

#[derive(Debug)]
pub struct Instruction {
    negate: bool,
    offset: i64,
    condition: Option<Condition>,
}

#[derive(Debug, Clone, Copy)]
pub enum Condition {
    LessThan(i64),
    MoreThan(i64),
}

impl Condition {
    fn is_satisfied(&self, acc: i64) -> bool {
        match self {
            Self::LessThan(x) => acc < *x,
            Self::MoreThan(x) => acc > *x,
        }
    }
}

impl Instruction {
    fn apply(&self, mut acc: i64) -> i64 {
        if self
            .condition
            .as_ref()
            .map(|x| x.is_satisfied(acc))
            .unwrap_or(true)
        {
            if self.negate {
                acc *= -1;
            }
            acc + self.offset
        } else {
            acc
        }
    }
    fn reverse(&self, target: RangeInclusive<i64>, ranges: &mut Vec<RangeInclusive<i64>>) {
        // target = (input * negate) + offset
        // target - offset = input * negate
        // given that negate is +-1
        // (target - offset) * negate = input
        // let mut out = Vec::with_capacity(2);

        let ap = |x| {
            let mut input = x - self.offset;
            if self.negate {
                input *= -1;
            }
            input
        };

        let mut applied = if self.negate {
            RangeInclusive {
                start: ap(target.last),
                last: ap(target.start),
            }
        } else {
            RangeInclusive {
                start: ap(target.start),
                last: ap(target.last),
            }
        };

        if let Some(condition) = self.condition {
            let not_applied =
            // clip the not_applied side to the failing side of the condition
            match condition {
                Condition::LessThan(x) => {
                    applied.last = applied.last.min(x - 1);

                    RangeInclusive { start: target.start.max(x), last: target.last }
                }
                Condition::MoreThan(x) => {
                    applied.start = applied.start.max(x + 1);
                    RangeInclusive { start: target.start, last: target.last.min(x) }
                }
            };
            if !not_applied.is_empty() {
                ranges.push(not_applied);
            }
        }
        if !applied.is_empty() {
            ranges.push(applied);
        }

        // if let Some(condition) = &self.condition
        //     && !condition.is_satisfied(target)
        // {
        //     out.push(target);
        // }
        //
        // if self
        //     .condition
        //     .as_ref()
        //     .map(|x| x.is_satisfied(input))
        //     .unwrap_or(true)
        // {
        //     out.push(input);
        // }
    }
}

pub fn parse(input: &str) -> Parsed {
    use nom::IResult;

    fn p(input: &str) -> IResult<&str, Instruction> {
        let (input, _) = tag("acc = ")(input)?;
        let (input, acc) = opt(tag("acc")).parse(input)?;
        let negate;
        let (input, offset) = match acc {
            Some(_) => {
                negate = false;
                let (input, _) = tag(" + ")(input)?;
                nom::character::complete::i64(input)?
            }
            None => {
                negate = true;
                let (input, num) = nom::character::complete::i64(input)?;
                let (input, _) = tag(" - acc")(input)?;
                (input, num)
            }
        };

        let (input, acc) = opt(tag(" if acc ")).parse(input)?;
        match acc {
            None => Ok((
                input,
                Instruction {
                    negate,
                    offset,
                    condition: None,
                },
            )),
            Some(_) => {
                let (input, ch) = alt((char('<'), char('>'))).parse(input)?;
                let (input, _) = space1(input)?;
                let (input, num) = nom::character::complete::i64(input)?;

                let condition = Some(match ch {
                    '<' => Condition::LessThan(num),
                    '>' => Condition::MoreThan(num),
                    _ => unreachable!(),
                });

                Ok((
                    input,
                    Instruction {
                        negate,
                        offset,
                        condition,
                    },
                ))
            }
        }
    }

    input
        .lines()
        .map(p)
        .map(|x| x.map(|x| x.1))
        .collect::<Result<Vec<_>, _>>()
        .unwrap()
}

pub fn part1(parsed: &Parsed) -> Solution {
    // dbg!(parsed);
    let mut acc = 2026;
    for instruction in parsed {
        // eprint!("acc = {}; op: {:?};", acc, instruction);
        acc = instruction.apply(acc);
        // eprintln!(" acc = {}", acc);
    }
    acc
}

pub fn merge(ranges: &mut Vec<RangeInclusive<i64>>) {
    ranges.sort_unstable_by_key(|x| x.start);

    let mut last_merged = 0;
    for next in 1..ranges.len() {
        let RangeInclusive {
            start: next_start,
            last: next_end,
        } = ranges[next];
        // let (next_start, next_end) = (ranges[next].start), *ranges[next].end());
        let RangeInclusive {
            start: merged_start,
            last: merged_end,
        } = ranges[last_merged];
        // let (merged_start, merged_end) = (ranges[last_merged].start(), *ranges[last_merged].end());

        if next_start <= merged_end.saturating_add(1) {
            if next_end > merged_end {
                ranges[last_merged] = RangeInclusive {
                    start: merged_start,
                    last: next_end,
                }
            }
        } else {
            last_merged += 1;
            ranges[last_merged] = RangeInclusive {
                start: next_start,
                last: next_end,
            }
        }
    }
    ranges.truncate(last_merged + 1);
}

pub fn part2(parsed: &Parsed) -> Solution {
    const STARTING_POINT: RangeInclusive<i64> = RangeInclusive {start: 2026, last: 2026};
    let mut current = vec![STARTING_POINT];
    let mut next = vec![];
    for instruction in parsed.iter().rev() {
        for item in current.drain(..) {
            instruction.reverse(item, &mut next);
        }
        merge(&mut next);
        std::mem::swap(&mut current, &mut next);
    }
    current.iter().map(|x| x.last - x.start + 1).sum()
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    const INPUT: &str = "acc = acc + 48 if acc < 460
acc = 1538 - acc
acc = 2109 - acc if acc > 1055
acc = acc + 513
acc = acc + -8 if acc > 1554
acc = 3937 - acc
acc = 4773 - acc if acc > 2385
acc = acc + 1 if acc > 2380
acc = 4765 - acc if acc < 2382
acc = acc + -1 if acc < 2384
acc = 4769 - acc if acc < 2385
acc = acc + -359";

    const P1_SOLUTION: Solution = 3545;
    const P2_SOLUTION: Solution = 40;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
    }
}
