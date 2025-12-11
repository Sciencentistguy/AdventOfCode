use std::{
    collections::{HashMap, HashSet},
    hash::RandomState,
};

use petgraph::{graph::NodeIndex, Graph};

pub struct Parsed<'a> {
    graph: Graph<&'a str, ()>,
    nodes: HashMap<&'a str, NodeIndex>,
}
type Solution = usize;

pub fn parse(input: &str) -> Parsed<'_> {
    let mut graph = Graph::new();

    let mut nodes = HashMap::new();

    for line in input.trim().lines() {
        let (source, rest) = line.split_once(':').unwrap();
        let dests = rest.split(' ').collect::<Vec<_>>();

        dbg!(source);
        dbg!(&dests);

        let source = *nodes
            .entry(source)
            .or_insert_with(|| graph.add_node(source));

        for dest in dests {
            let dest = *nodes.entry(dest).or_insert_with(|| graph.add_node(dest));
            if graph.find_edge(source, dest).is_none() {
                graph.add_edge(source, dest, ());
            }
        }
    }

    Parsed { graph, nodes }
}

pub fn part1(Parsed { graph, nodes }: &Parsed) -> Solution {
    let source = nodes.get("you").unwrap();
    let dest = nodes.get("out").unwrap();

    paths_from_to(graph, source, dest)
}

fn paths_from_to(graph: &Graph<&'_ str, ()>, from: &NodeIndex, to: &NodeIndex) -> usize {
    petgraph::algo::all_simple_paths::<Vec<_>, _, RandomState>(graph, *from, *to, 0, None)
        .count()
}

pub fn part2(Parsed { graph, nodes }: &Parsed) -> Solution {
    let svr = nodes.get("svr").unwrap();
    let out = nodes.get("out").unwrap();
    let fft = nodes.get("fft").unwrap();
    let dac = nodes.get("dac").unwrap();

    std::thread::scope(|f| {
        let svr_dac = f.spawn(|| dbg!(paths_from_to(graph, svr, dac)));
        let dac_fft = f.spawn(|| dbg!(paths_from_to(graph, dac, fft)));
        let fft_out = f.spawn(|| dbg!(paths_from_to(graph, fft, out)));

        let svr_fft = f.spawn(|| dbg!(paths_from_to(graph, svr, fft)));
        let fft_dac = f.spawn(|| dbg!(paths_from_to(graph, fft, dac)));
        let dac_out = f.spawn(|| dbg!(paths_from_to(graph, dac, out)));

        (svr_dac.join().unwrap() * dac_fft.join().unwrap() * fft_out.join().unwrap())
            + (svr_fft.join().unwrap() * fft_dac.join().unwrap() * dac_out.join().unwrap())
    })
}

pub fn run(input: &str) {
    let parsed = parse(input);
    println!("Part 1: {}", part1(&parsed));
    println!("Part 2: {}", part2(&parsed));
}

#[cfg(test)]
mod tests {
    use super::*;

    const P1_INPUT: &str = "aaa: you hhh
you: bbb ccc
bbb: ddd eee
ccc: ddd eee fff
ddd: ggg
eee: out
fff: out
ggg: out
hhh: ccc fff iii
iii: out
";

    const P2_INPUT: &str = "svr: aaa bbb
aaa: fft
fft: ccc
bbb: tty
tty: ccc
ccc: ddd eee
ddd: hub
hub: fff
eee: dac
dac: fff
fff: ggg hhh
ggg: out
hhh: out
";

    const P1_SOLUTION: Solution = 5;
    const P2_SOLUTION: Solution = 2;

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(P1_INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(P2_INPUT)), P2_SOLUTION);
    }
}
