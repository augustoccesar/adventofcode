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
            let min = min_instructions(barcode);

            result += min;
        }

        result.to_string()
    }

    fn part_two(&self) -> String {
        let barcode = self.read_default_input().replace("\n", "");

        min_instructions(&barcode).to_string()
    }
}

fn min_instructions(barcode: &str) -> usize {
    let barcode = barcode.as_bytes();

    'outter: for pattern_len in 1..=barcode.len() {
        for i in 0..pattern_len {
            let mut required_color = barcode[i];

            for j in (i..barcode.len()).step_by(pattern_len) {
                if barcode[j] == b'?' {
                    continue;
                }

                if required_color == b'?' {
                    required_color = barcode[j];
                    continue;
                }

                if barcode[j] != required_color {
                    continue 'outter;
                }
            }
        }

        return pattern_len;
    }

    barcode.len()
}
