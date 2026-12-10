// use bimap::BiHashMap;
use common::Vec2D;
use rustc_hash::{FxHashMap, FxHashSet};

// type Parsed<'a> = BiHashMap<Label<'a>, Rule<'a>>;
type Parsed<'a> = FxHashMap<Label<'a>, Rule<'a>>;
type Solution = String;

type Label<'a> = &'a str;

#[derive(PartialEq, PartialOrd, Ord, Hash, Eq, Debug)]
pub enum Rule<'a> {
    Specific(Vec2D<i64>),
    Relative {
        p1: Label<'a>,
        p2: Label<'a>,
        offset: Vec2D<i64>,
    },
    Between {
        p1: Label<'a>,
        p_mid: Label<'a>,
        p2: Label<'a>,
    },
}

pub fn parse(input: &str) -> Parsed<'_> {
    let mut map = Parsed::default();
    for line in input.lines() {
        let mut words = line.split_ascii_whitespace();
        let label = words.next().unwrap();
        let _is = words.next().unwrap();
        debug_assert_eq!(_is, "is");
        match words.next().unwrap() {
            "at" => {
                let coords = words.next().unwrap().parse().unwrap();
                map.insert(label, Rule::Specific(coords));
            }
            "between" => {
                let p1 = words.next().unwrap();
                let _and = words.next().unwrap();
                debug_assert_eq!(_and, "and");
                let p2 = words.next().unwrap();
                map.insert(
                    label,
                    Rule::Between {
                        p1,
                        p_mid: label,
                        p2,
                    },
                );
            }
            x => {
                let coords = x.parse().unwrap();
                let _from = words.next().unwrap();
                debug_assert_eq!(_from, "from");
                let p2 = words.next().unwrap();
                map.insert(
                    label,
                    Rule::Relative {
                        p1: label,
                        p2,
                        offset: coords,
                    },
                );
            }
        }
    }
    map
}

fn evaluate(ruleset: &Parsed, rule: &Rule) -> Option<Vec2D<i64>> {
    match rule {
        Rule::Specific(x) => Some(*x),
        Rule::Between { p1, p_mid: _, p2 } => {
            let p1 = ruleset.get(p1)?;
            let p1 = evaluate(ruleset, p1)?;
            let p2 = ruleset.get(p2)?;
            let p2 = evaluate(ruleset, p2)?;
            Some((p1 + p2) / 2)
        }
        Rule::Relative { p1: _, p2, offset } => {
            let p2 = ruleset.get(p2)?;
            let p2 = evaluate(ruleset, p2)?;
            Some(p2 + *offset)
        }
    }
}

pub fn part1(parsed: &Parsed) -> Solution {
    let shovel = parsed.get("SHOVEL").unwrap();
    let position = evaluate(parsed, shovel).unwrap();
    format!("{},{}", position.x, position.y)
}

pub fn part2(rules: &Parsed) -> Solution {
    let mut points: FxHashMap<_, _> = rules
        .iter()
        .filter_map(|x| Some((x.0, evaluate(rules, x.1)?)))
        .collect();

    let mut prev_num_points = 0;

    // the missing points are:
    // flipped relative rules
    // between rules with from and p1
    while points.len() > prev_num_points {
        prev_num_points = points.len();
        for rule in rules {
            match rule.1 {
                Rule::Relative { p1, p2, offset } => {
                    // p1 is offset from p2
                    // p1 = offset + p2
                    // p1 - p2 = offset
                    // -p2 = offset - p1
                    // p2 = p1 - offset
                    //
                    let p1_ = points.get(p1);
                    let p2_ = points.get(p2);
                    match (p1_, p2_) {
                        (Some(p1_), None) => {
                            let p2_ = *p1_ - *offset;
                            points.insert(p2, p2_);
                        }
                        (None, Some(p2_)) => {
                            let p1_ = *p2_ + *offset;
                            points.insert(p1, p1_);
                        }
                        (None, None) | (Some(_), Some(_)) => { /* nothing to do */ }
                    }
                }
                Rule::Between { p1, p_mid, p2 } => {
                    // p_mid is between p1 and p2
                    // p+mid = (p1 + p2) / 2
                    let p1_ = points.get(p1);
                    let p2_ = points.get(p2);
                    let p_mid_ = points.get(p_mid);
                    match (p1_, p_mid_, p2_) {
                        (Some(p1_), Some(p_mid_), None) => {
                            // p_mid = (p1 + p2) / 2
                            // 2p_min = p1 + p2
                            // 2p_mid - p1 = p2
                            let p2_ = (*p_mid_ * 2) - *p1_;
                            points.insert(p2, p2_);
                        }
                        (None, Some(p_mid_), Some(p2_)) => {
                            // p_mid = (p1 + p2) / 2
                            // 2p_min = p1 + p2
                            // 2p_mid - p2 = p1
                            let p1_ = (*p_mid_ * 2) - *p2_;
                            points.insert(p1, p1_);
                        }

                        (Some(p1_), None, Some(p2_)) => {
                            let mid = (*p1_ + *p2_) / 2;
                            points.insert(p_mid, mid);
                        }

                        _ => {}
                    }
                }
                Rule::Specific(_) => {}
            }
        }
    }

    dbg!(points.len());
    dbg!(rules.len());

    // slow as shit
    let backwards = points
        .iter()
        .map(|(k, v)| (*v, **k))
        .collect::<FxHashMap<_, _>>();
    for (_, point) in points {
        const CORNERS: [Vec2D<i64>; 5] = [
            Vec2D { x: 0, y: 0 },
            Vec2D { x: 1, y: -1 },
            Vec2D { x: 1, y: 1 },
            Vec2D { x: -1, y: -1 },
            Vec2D { x: -1, y: 1 },
        ];
        if CORNERS
            .iter()
            .all(|c| backwards.contains_key(&(point + *c)))
        {
            return std::format!("{},{}", point.x, point.y);
        }
    }

    unreachable!()
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    const INPUT: &str = "A is at 10606,13707
B is +17,-161 from A
C is -91,+60 from D
E is at 10379,13888
G is +0,-0 from H
SHOVEL is between F and C
F is at 9960,13817
D is between E and B
";

    const P1_SOLUTION: &str = "10185,13797";

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
}
