use std::unreachable;

use crate::Day;

pub struct Day03 {}

impl Day for Day03 {
    fn year(&self) -> u16 {
        2026
    }

    fn day(&self) -> u8 {
        3
    }

    fn part_one(&self) -> String {
        let map = Map::parse(&self.read_default_input());

        let mut result = 0;
        for tree_pos in map.trees_positions.iter() {
            result += count_squares_1(tree_pos, &map);
        }

        result.to_string()
    }

    fn part_two(&self) -> String {
        let map = Map::parse(&self.read_default_input());

        let mut result = 0;
        for tree_pos in map.trees_positions.iter() {
            result += count_squares_2(tree_pos, &map);
        }

        result.to_string()
    }
}

#[derive(Debug)]
struct Pos {
    x: usize,
    y: usize,
}

impl From<(usize, usize)> for Pos {
    fn from(value: (usize, usize)) -> Self {
        Self {
            x: value.0,
            y: value.1,
        }
    }
}

struct Map {
    pub trees_positions: Vec<Pos>,

    inner: Vec<Vec<bool>>,
}

impl Map {
    pub fn parse(input: &str) -> Self {
        let lines: Vec<&str> = input.lines().collect();

        let mut map: Vec<Vec<bool>> = vec![vec![false; lines[0].len()]; lines.len()];
        let mut trees_positions = vec![];

        for (y, line) in lines.iter().enumerate() {
            for (x, item) in line.chars().enumerate() {
                let value = if item == '.' {
                    false
                } else if item == '#' {
                    trees_positions.push((x, y).into());
                    true
                } else {
                    unreachable!()
                };

                map[y][x] = value;
            }
        }

        Self {
            inner: map,
            trees_positions,
        }
    }

    pub fn get(&self, pos: &Pos) -> bool {
        self.inner[pos.y][pos.x]
    }

    pub fn height(&self) -> usize {
        self.inner.len()
    }

    pub fn width(&self) -> usize {
        self.inner[0].len()
    }

    pub fn valid_position(&self, pos: &Pos) -> bool {
        pos.y < self.height() && pos.x < self.width()
    }
}

fn count_squares_1(pos: &Pos, map: &Map) -> usize {
    if pos.x == map.width() - 1 {
        return 0;
    }

    let mut result = 0;
    for next_x in (pos.x + 1)..map.width() {
        let side_size = next_x - pos.x;

        let vertices = [
            (next_x, pos.y).into(),             // right vertice
            (pos.x, pos.y + side_size).into(),  // bottom vertice
            (next_x, pos.y + side_size).into(), // diagonal vertice
        ];

        if vertices
            .iter()
            .all(|vertice| map.valid_position(vertice) && map.get(vertice))
        {
            result += 1;
        }
    }

    result
}

fn count_squares_2(pos: &Pos, map: &Map) -> usize {
    let possible_right_vertices = map
        .trees_positions
        .iter()
        .filter(|tree_pos| tree_pos.x > pos.x && tree_pos.y >= pos.y)
        .collect::<Vec<&Pos>>();

    let mut result = 0;
    for possible_right_vertice in possible_right_vertices {
        let x_modifier = possible_right_vertice.x - pos.x;
        let y_modifier = possible_right_vertice.y - pos.y;

        let Some(diagonal_x) = possible_right_vertice.x.checked_sub(y_modifier) else {
            continue;
        };
        let Some(diagonal_y) = possible_right_vertice.y.checked_add(x_modifier) else {
            continue;
        };
        let diagonal_vertice: Pos = (diagonal_x, diagonal_y).into();

        let Some(bottom_x) = diagonal_vertice.x.checked_sub(x_modifier) else {
            continue;
        };
        let Some(bottom_y) = diagonal_vertice.y.checked_sub(y_modifier) else {
            continue;
        };
        let bottom_vertice: Pos = (bottom_x, bottom_y).into();

        if [
            pos,
            possible_right_vertice,
            &diagonal_vertice,
            &bottom_vertice,
        ]
        .iter()
        .all(|vertice| map.valid_position(*vertice) && map.get(*vertice))
        {
            result += 1;
        }
    }

    result
}
