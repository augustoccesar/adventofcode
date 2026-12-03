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
        for tree_pos in map.all_trees().iter() {
            result += count_squares(tree_pos, &map);
        }

        result.to_string()
    }

    fn part_two(&self) -> String {
        "-".to_owned()
    }
}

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
    inner: Vec<Vec<bool>>,
}

impl Map {
    pub fn parse(input: &str) -> Self {
        let lines: Vec<&str> = input.lines().collect();

        let mut map: Vec<Vec<bool>> = vec![vec![false; lines[0].len()]; lines.len()];

        for (y, line) in lines.iter().enumerate() {
            for (x, item) in line.chars().enumerate() {
                let value = if item == '.' {
                    false
                } else if item == '#' {
                    true
                } else {
                    unreachable!()
                };

                map[y][x] = value;
            }
        }

        Self { inner: map }
    }

    pub fn all_trees(&self) -> Vec<Pos> {
        let mut trees_positions = vec![];
        for (y, rows) in self.inner.iter().enumerate() {
            for (x, is_tree) in rows.iter().enumerate() {
                if *is_tree {
                    trees_positions.push((x, y).into());
                }
            }
        }

        trees_positions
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

fn count_squares(pos: &Pos, map: &Map) -> usize {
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
