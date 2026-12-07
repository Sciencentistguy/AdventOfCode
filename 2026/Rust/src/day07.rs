// use bimap::BiHashMap;
use common::Vec2D;
use rustc_hash::FxHashMap;

// type Parsed<'a> = BiHashMap<Label<'a>, Rule<'a>>;
type Parsed<'a> = FxHashMap<Label<'a>, Rule<'a>>;
type Solution = String;

type Label<'a> = &'a str;

#[derive(PartialEq, PartialOrd, Ord, Hash, Eq, Debug)]
pub enum Rule<'a> {
    Specific(Vec2D<i64>),
    Relative { from: Label<'a>, offset: Vec2D<i64> },
    Between { p1: Label<'a>, p2: Label<'a> },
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
                map.insert(label, Rule::Between { p1, p2 });
            }
            x => {
                let coords = x.parse().unwrap();
                let _from = words.next().unwrap();
                debug_assert_eq!(_from, "from");
                let x = words.next().unwrap();
                map.insert(
                    label,
                    Rule::Relative {
                        from: x,
                        offset: coords,
                    },
                );
            }
        }
    }
    map
}

fn evaluate(ruleset: &Parsed, rule: &Rule) -> Vec2D<i64> {
    match rule {
        Rule::Specific(x) => *x,
        Rule::Between { p1, p2 } => {
            let p1 = ruleset.get(p1).unwrap();
            let p1 = evaluate(ruleset, p1);
            let p2 = ruleset.get(p2).unwrap();
            let p2 = evaluate(ruleset, p2);
            (p1 + p2) / 2
        }
        Rule::Relative { from, offset } => {
            let from = ruleset.get(from).unwrap();
            let from = evaluate(ruleset, from);
            from + *offset
        }
    }
}

pub fn part1(parsed: &Parsed) -> Solution {
    let shovel = parsed.get("SHOVEL").unwrap();
    let position = evaluate(parsed, shovel);
    format!("{},{}", position.x, position.y)
}

pub fn part2(parsed: &Parsed) -> Solution {
    todo!()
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
