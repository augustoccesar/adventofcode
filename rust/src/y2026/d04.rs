use std::{println, unreachable};

use crate::Day;

pub struct Day04 {}

impl Day for Day04 {
    fn year(&self) -> u16 {
        2026
    }

    fn day(&self) -> u8 {
        4
    }

    fn part_one(&self) -> String {
        let mut result = 0;
        for barcode in self.read_default_input().lines() {
            let size = min_instructions(&barcode.chars().collect::<Vec<char>>());
            // println!("{}: {}", barcode, size);

            result += size;
        }

        result.to_string()
    }

    fn part_two(&self) -> String {
        "-".to_owned()
    }
}

fn min_instructions(barcode: &[char]) -> usize {
    let question_marks_count = barcode.iter().filter(|item| **item == '?').count();
    if question_marks_count == barcode.len() || question_marks_count == barcode.len() - 1 {
        return 1;
    }

    if question_marks_count == 0 {
        return min_repeating_pattern(barcode);
    }

    let mut smallest = usize::MAX;
    'outter: for (i, character) in barcode.iter().enumerate() {
        if *character == '?' {
            for replacement in ['r', 'o', 'y', 'g', 'b', 'v'] {
                let mut new_barcode = barcode.to_vec();
                new_barcode[i] = replacement;

                let min = min_instructions(&new_barcode);
                if min < smallest {
                    smallest = min;
                }

                if smallest == 2 {
                    break 'outter; // Can't be smaller than this
                }
            }
        }
    }

    if smallest == usize::MAX {
        return barcode.len();
    }

    return smallest;
}

fn min_repeating_pattern(input: &[char]) -> usize {
    'outter: for len in 1..=input.len() {
        if len == input.len() {
            return len;
        }

        let base = &input[0..len];

        let chunks = input.chunks(len);
        for chunk in chunks {
            if chunk.len() == len {
                if chunk != base {
                    continue 'outter;
                }
            } else {
                if chunk != &base[0..chunk.len()] {
                    continue 'outter;
                }
            }
        }

        return len;
    }

    unreachable!()
}
