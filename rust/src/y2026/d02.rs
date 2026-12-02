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
        "-".to_owned()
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
