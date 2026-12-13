use bstr::*;

type Parsed<'a> = Rules<'a>;
type Solution = String;

pub struct Rules<'a> {
    seed: &'a str,
    length: usize,
    start: usize,
}

pub fn parse(input: &str) -> Parsed<'_> {
    let mut lines = input.lines();
    let seed = &lines.next().unwrap()[6..];
    let start = lines.next().unwrap()[16..].parse().unwrap();
    let length = lines.next().unwrap()[17..].parse().unwrap();
    Rules {
        seed,
        length,
        start,
    }
}

pub fn part1(rules: &Parsed) -> Solution {
    let mut string = rules.seed.as_bytes().to_owned();
    let target_len = rules.length + rules.start;
    let mut n = 1;
    while string.len() < target_len {
        // dbg!(n);
        // dbg!(&string.to_str());
        let from = &string[n - 1..][..n];
        // dbg!(from.to_str());
        let mut v = from.to_owned();
        v.reverse();
        // dbg!(v.to_str());
        string.extend_from_slice(&v);
        n += 1;
    }

    string[rules.start - 1..][..rules.length]
        .to_str()
        .unwrap()
        .to_owned()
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

    const INPUT: &str = "Seed: abcde
Password start: 60
Password length: 8";

    const P1_SOLUTION: &str = "dceacbed";
    // const P2_SOLUTION: Solution = todo!();

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
    // #[test]
    // fn test_part2() {
    //     assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
    // }
}
