use std::collections::HashMap;

use crate::Day;

pub struct Day07 {}

impl Day for Day07 {
    fn year(&self) -> u16 {
        2026
    }

    fn day(&self) -> u8 {
        7
    }

    fn part_one(&self) -> String {
        let locations = parse_input(&self.read_default_input());
        let mut resolved_positions = HashMap::new();

        let shovel_position = resolve("SHOVEL", &locations, &mut resolved_positions);

        format!("{},{}", shovel_position.x, shovel_position.y)
    }

    fn part_two(&self) -> String {
        "-".to_owned()
    }
}

#[derive(Debug, Clone)]
struct Position2D {
    x: i64,
    y: i64,
}

impl From<(i64, i64)> for Position2D {
    fn from(value: (i64, i64)) -> Self {
        Self {
            x: value.0,
            y: value.1,
        }
    }
}

impl Position2D {
    fn parse(input: &str) -> Self {
        let mut tokens = input.trim().split(",");
        let x = tokens
            .next()
            .expect("Input position must have an x")
            .parse::<i64>()
            .expect("x position must be valid i64");
        let y = tokens
            .next()
            .expect("Input position must have an y")
            .parse::<i64>()
            .expect("y position must be valid i64");

        Self { x, y }
    }

    fn sum(&self, rhs: &Self) -> Self {
        Self::from((self.x + rhs.x, self.y + rhs.y))
    }
}

type LocationName = String;

#[derive(Debug)]
struct PreciseLocation {
    name: LocationName,
    position: Position2D,
}

#[derive(Debug)]
struct RelativeLocation {
    name: LocationName,
    from: LocationName,
    modifier: Position2D,
}

#[derive(Debug)]
struct BetweenLocation {
    name: LocationName,
    left: LocationName,
    right: LocationName,
}

#[derive(Debug)]
enum Location {
    Precise(PreciseLocation),
    Relative(RelativeLocation),
    Between(BetweenLocation),
}

impl Location {
    fn name(&self) -> &str {
        match self {
            Location::Precise(precise_location) => &precise_location.name,
            Location::Relative(relative_location) => &relative_location.name,
            Location::Between(between_location) => &between_location.name,
        }
    }
}

fn parse_input(input: &str) -> HashMap<String, Location> {
    let mut locations = HashMap::new();

    for line in input.lines() {
        let tokens = line.split(" ").collect::<Vec<&str>>();
        let location_name = tokens[0].to_string();

        if tokens[1] == "is" && tokens[2] == "at" {
            locations.insert(
                location_name.clone(),
                Location::Precise(PreciseLocation {
                    name: location_name.clone(),
                    position: Position2D::parse(tokens[3]),
                }),
            );
        } else if tokens[1] == "is" && tokens[2] == "between" {
            locations.insert(
                location_name.clone(),
                Location::Between(BetweenLocation {
                    name: location_name.clone(),
                    left: tokens[3].to_string(),
                    right: tokens[5].to_string(),
                }),
            );
        } else {
            locations.insert(
                location_name.clone(),
                Location::Relative(RelativeLocation {
                    name: location_name.clone(),
                    from: tokens[4].to_string(),
                    modifier: Position2D::parse(tokens[2]),
                }),
            );
        }
    }

    locations
}

fn resolve<'location_map>(
    name: &str,
    locations_map: &'location_map HashMap<String, Location>,
    resolved_positions: &mut HashMap<&'location_map str, Position2D>,
) -> Position2D {
    let location = locations_map
        .get(name)
        .expect("All locations must exist on map");

    if let Some(resolved_position) = resolved_positions.get(location.name()) {
        return resolved_position.clone();
    }

    match location {
        Location::Precise(precise_location) => {
            let position = precise_location.position.clone();
            resolved_positions.insert(location.name(), position.clone());

            position
        }
        Location::Relative(relative_location) => {
            let relative_location_position =
                resolve(&relative_location.from, locations_map, resolved_positions);

            let resolved_position = relative_location_position.sum(&relative_location.modifier);
            resolved_positions.insert(location.name(), resolved_position.clone());

            resolved_position
        }
        Location::Between(between_location) => {
            let left_location_position =
                resolve(&between_location.left, locations_map, resolved_positions);
            let right_location_position =
                resolve(&between_location.right, locations_map, resolved_positions);

            let x_diff = (right_location_position.x - left_location_position.x) / 2;
            let y_diff = (right_location_position.y - left_location_position.y) / 2;
            let modifier = (x_diff, y_diff).into();

            let resolved_position = left_location_position.sum(&modifier);
            resolved_positions.insert(location.name(), resolved_position.clone());

            resolved_position
        }
    }
}
