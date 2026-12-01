use std::collections::{HashMap, hash_map};

use itertools::Itertools;

use crate::Day;

pub struct Day01 {}

impl Day for Day01 {
    fn year(&self) -> u16 {
        2026
    }

    fn day(&self) -> u8 {
        1
    }

    fn part_one(&self) -> String {
        mult_top_3(&generate_count_map(&self.read_default_input()), Order::Desc).to_string()
    }

    fn part_two(&self) -> String {
        mult_top_3(&generate_count_map(&self.read_default_input()), Order::Asc).to_string()
    }
}

enum Order {
    Asc,
    Desc,
}

fn generate_count_map(input: &str) -> HashMap<u32, usize> {
    let mut count_map: HashMap<u32, usize> = HashMap::new();

    for line in input.lines() {
        let id = line
            .parse::<u32>()
            .expect("Each line should be a valid u32");

        match count_map.entry(id) {
            hash_map::Entry::Occupied(mut occupied_entry) => {
                let entry = occupied_entry.get_mut();
                *entry += 1;
                *entry
            }
            hash_map::Entry::Vacant(vacant_entry) => {
                vacant_entry.insert(1);
                1
            }
        };
    }

    count_map
}

fn mult_top_3(count_map: &HashMap<u32, usize>, order: Order) -> u32 {
    count_map
        .iter()
        .sorted_by(|a, b| match order {
            Order::Asc => a.1.cmp(b.1),
            Order::Desc => b.1.cmp(a.1),
        })
        .take(3)
        .map(|it| *it.0)
        .reduce(|acc, it| acc * it)
        .expect("Result should not be empty")
}
