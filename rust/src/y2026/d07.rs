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
        "-".to_owned()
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

fn parse_input(input: &str) -> Vec<Location> {
    let mut locations = Vec::new();

    for line in input.lines() {
        let tokens = line.split(" ").collect::<Vec<&str>>();
        let location_name = tokens[0].to_string();

        if tokens[1] == "is" && tokens[2] == "at" {
            locations.push(Location::Precise(PreciseLocation {
                name: location_name.clone(),
                position: Position2D::parse(tokens[3]),
            }));
        } else if tokens[1] == "is" && tokens[2] == "between" {
            locations.push(Location::Between(BetweenLocation {
                name: location_name.clone(),
                left: tokens[3].to_string(),
                right: tokens[4].to_string(),
            }));
        } else {
            locations.push(Location::Relative(RelativeLocation {
                name: location_name.clone(),
                from: tokens[4].to_string(),
                modifier: Position2D::parse(tokens[2]),
            }));
        }
    }

    locations
}
