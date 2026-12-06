use std::collections::{VecDeque, hash_map::Entry};

use common::Vec2D;
use itertools::Itertools;
use petgraph::prelude::*;
use rustc_hash::{FxHashMap, FxHashSet};

type Parsed = UnGraph<u32, ()>;
type Solution = u32;

pub fn parse(input: &str) -> Parsed {
    Parsed::from_edges(input.lines().flat_map(|line| {
        let (node, edges) = line.split_once('-').unwrap();
        let node: u32 = node.parse().unwrap();
        edges.split(',').map(move |x| (node, x.parse().unwrap()))
    }))
}

fn get_distances(graph: &Parsed, corner: NodeIndex<u32>) -> FxHashMap<NodeIndex<u32>, u32> {
    let mut distances = FxHashMap::<NodeIndex, u32>::default();
    let mut queue = VecDeque::new();
    queue.push_back(corner);
    distances.insert(corner, 0);
    while let Some(prev) = queue.pop_front() {
        for edge in graph.edges(prev) {
            let next = edge.target();
            let distance = distances.get(&prev).unwrap() + 1;
            if let Entry::Vacant(entry) = distances.entry(next) {
                entry.insert(distance);
                queue.push_back(next);
            }
        }
    }
    distances
}

pub fn part1(graph: &Parsed) -> Solution {
    let corners = graph
        .node_indices()
        .filter(|ix| graph.edges(*ix).count() == 2)
        .collect::<Vec<_>>();
    assert!(corners.len() == 4);

    let mut valid = FxHashSet::from_iter(graph.node_indices());

    let corner1 = corners[0];
    let distances = get_distances(graph, corner1);
    let opposite = distances.iter().max_by_key(|x| x.1).unwrap();
    let distance_to_middle = opposite.1 / 2;

    valid.retain(|x| distances.get(x) == Some(&distance_to_middle));

    let corner2 = corners
        .iter()
        .find(|c| distances[c] == distance_to_middle)
        .unwrap();
    let distances = get_distances(graph, *corner2);
    valid.retain(|x| distances.get(x) == Some(&distance_to_middle));

    let nx = valid
        .iter()
        .exactly_one()
        .expect("should not find more than once centre");

    nx.index() as u32
}

pub fn part2(graph: &Parsed) -> String {
    let corners = graph
        .node_indices()
        .filter(|ix| graph.edges(*ix).count() == 2)
        .collect::<Vec<_>>();
    assert!(corners.len() == 4);

    let corner1 = corners[0];
    let distances1 = get_distances(graph, corner1);
    let opposite = distances1.iter().max_by_key(|x| x.1).unwrap();
    let distance_to_middle = opposite.1 / 2;

    let corner2 = corners
        .iter()
        .find(|c| distances1[c] == distance_to_middle)
        .unwrap();
    let distances2 = get_distances(graph, *corner2);

    let mut grid: std::collections::HashMap<NodeIndex, Vec2D<i32>, rustc_hash::FxBuildHasher> =
        FxHashMap::default();
    grid.insert(corner1, Vec2D::new(0, 0));
    grid.insert(*corner2, Vec2D::new(distance_to_middle as _, 0));

    // avoid any disconnected nodes
    for &node in distances1.keys() {
        // distance1 = |corner1.x - node.x| + |corner1.y - node.y|
        // distance2 = |corner2.x - node.x| + |corner2.y - node.y|
        // therefore
        // distance1 = |0 - node.x| + |0 - node.y|
        // distance2 = |distance_to_middle - node.x| + |0 - node.y|
        // distance1 = x + y
        // distance2 = distance_to_middle - x + y
        // y = distance1 - x
        // distance2 = distance_to_middle - x + (distance1 - x)
        // distance2 = distance_to_middle + distance1 - 2x
        // distance2 + 2x = distance_to_middle + distance1
        // 2x = distance_to_middle + distance1 - distance2
        // x = (distance_to_middle + distance1 - distance2)/2

        let distance1 = distances1[&node];
        let distance2 = distances2[&node];
        let x = (distance_to_middle + distance1 - distance2) / 2;
        let y = distance1 - x;

        grid.insert(
            node,
            Vec2D {
                x: x as i32,
                y: y as i32,
            },
        );
    }

    const LIGHT_1_ID: usize = 1;
    const LIGHT_2_ID: usize = 2;
    const LIGHT_3_ID: usize = 3;

    #[cfg(test)]
    mod constants {
        use common::Vec2D;
        pub const SOLUTION_LIGHT_ID: usize = 7;
        pub const LIGHT_1_TARGET: Vec2D<i32> = Vec2D::new(11, 20);
        pub const LIGHT_2_TARGET: Vec2D<i32> = Vec2D::new(10, 22);
        pub const LIGHT_3_TARGET: Vec2D<i32> = Vec2D::new(12, 20);
    }

    #[cfg(not(test))]
    mod constants {
        use common::Vec2D;
        pub const SOLUTION_LIGHT_ID: usize = 2026;
        pub const LIGHT_1_TARGET: Vec2D<i32> = Vec2D::new(47, 30);
        pub const LIGHT_2_TARGET: Vec2D<i32> = Vec2D::new(29, 59);
        pub const LIGHT_3_TARGET: Vec2D<i32> = Vec2D::new(56, 35);
    }

    use constants::*;

    let light_1_coords = *grid.get(&NodeIndex::new(LIGHT_1_ID)).unwrap();
    let light_2_coords = *grid.get(&NodeIndex::new(LIGHT_2_ID)).unwrap();
    let light_3_coords = *grid.get(&NodeIndex::new(LIGHT_3_ID)).unwrap();
    let solution_light_coords = *grid.get(&NodeIndex::new(SOLUTION_LIGHT_ID)).unwrap();

    // These three transformations comprise the generating set of the group D4 (the symmetry group
    // of a square):
    // - swap x and y
    // - negate x
    // - negate y
    for swap in [true, false] {
        for negatex in [true, false] {
            for negatey in [true, false] {
                // Applies the given generating set to a coordinate
                let apply = |coord: Vec2D<i32>| {
                    let mut coord = Vec2D {
                        x: if negatex { -coord.x } else { coord.x },
                        y: if negatey { -coord.y } else { coord.y },
                    };
                    if swap {
                        std::mem::swap(&mut coord.x, &mut coord.y);
                    }
                    coord
                };

                // apply(coord) + translation = target
                // therefore:
                let translation = LIGHT_1_TARGET - apply(light_1_coords);

                // if applying the same transformation to lights 2 and 3 results in their proscribed
                // targets, we have the right one
                if apply(light_2_coords) + translation == LIGHT_2_TARGET
                    && apply(light_3_coords) + translation == LIGHT_3_TARGET
                {
                    let x = apply(solution_light_coords) + translation;
                    return format!("{},{}", x.x, x.y);
                }
            }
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

    const INPUT: &str = "7-8
6-9,8
1-4,6
5-7,6,2
9-2,4
3-1
8-3
";

    const P1_SOLUTION: Solution = 6;
    const P2_SOLUTION: &str = "12,22";

    #[test]
    fn test_part1() {
        assert_eq!(part1(&parse(INPUT)), P1_SOLUTION);
    }
    #[test]
    fn test_part2() {
        assert_eq!(part2(&parse(INPUT)), P2_SOLUTION);
    }
}
