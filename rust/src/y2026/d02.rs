use std::{
    cmp::Ordering,
    collections::{HashMap, hash_map},
};

use crate::Day;

pub struct Day02 {}

impl Day for Day02 {
    fn year(&self) -> u16 {
        2026
    }

    fn day(&self) -> u8 {
        2
    }

    fn part_one(&self) -> String {
        let mut curr_waypoint = 'r';
        let mut steps = 0;

        for target_waypoint in self.read_default_input().chars() {
            let curr_idx = waypoint_idx(curr_waypoint);
            let target_idx = waypoint_idx(target_waypoint);

            if target_idx == curr_idx {
                steps += 6;
            } else if target_idx < curr_idx {
                steps += (5 - curr_idx) + (1 + target_idx);
            } else if target_idx > curr_idx {
                steps += target_idx - curr_idx;
            }

            curr_waypoint = target_waypoint;
        }

        steps.to_string()
    }

    fn part_two(&self) -> String {
        let mut available_waypoints: HashMap<char, usize> = HashMap::new();
        let program = self.read_default_input();
        let program_len = program.len();

        for waypoint in program.chars() {
            match available_waypoints.entry(waypoint) {
                hash_map::Entry::Occupied(mut occupied_entry) => {
                    *(occupied_entry.get_mut()) += 1;
                }
                hash_map::Entry::Vacant(vacant_entry) => {
                    vacant_entry.insert(1);
                }
            }
        }

        let mut curr_waypoint = 'r';
        let mut steps = 0;

        for _ in 0..program_len {
            let mut furtherst = ('-', 0);

            for (waypoint, available) in &available_waypoints {
                if *available == 0 {
                    continue;
                }

                let distance = waypoint_distance(curr_waypoint, *waypoint);
                if distance > furtherst.1 {
                    furtherst = (*waypoint, distance)
                }
            }

            steps += furtherst.1;
            curr_waypoint = furtherst.0;

            *(available_waypoints
                .get_mut(&furtherst.0)
                .expect("Waypoint should exist")) -= 1;
        }

        steps.to_string()
    }
}

fn waypoint_distance(waypoint_a: char, waypoint_b: char) -> usize {
    let idx_a = waypoint_idx(waypoint_a);
    let idx_b = waypoint_idx(waypoint_b);

    match idx_b.cmp(&idx_a) {
        Ordering::Less => (5 - idx_a) + (1 + idx_b),
        Ordering::Equal => 6,
        Ordering::Greater => idx_b - idx_a,
    }
}

fn waypoint_idx(waypoint: char) -> usize {
    match waypoint {
        'r' => 0,
        'o' => 1,
        'y' => 2,
        'g' => 3,
        'b' => 4,
        'v' => 5,
        _ => panic!("Invalid waypoint:{waypoint}"),
    }
}
