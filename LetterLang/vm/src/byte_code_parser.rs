use crate::letter_value::{LetterValue, to_letter_value};
use crate::byte_code::*;

#[derive(Debug)]
pub struct ByteCodeData {
    pub byte_code: Vec<u8>,
    pub constants: Vec<LetterValue>,
}

pub fn parse_byte_code(bc_str: &str) -> Option<ByteCodeData> {
    let mut constants: Vec<LetterValue> = vec![];
    let mut byte_code: Vec<u8> = vec![];
    let mut parsing_byte_code = false;

    for line in bc_str.lines() {
        if line == "constants:" || line == "" {
            continue;
        }
        if line == "code:" {
            parsing_byte_code = true;
            continue;
        }

        let trimmed_line = line.trim_start();

        if parsing_byte_code {
            let opcode = name_to_opcode(trimmed_line)
                .map(|oc| oc as u8)
                .unwrap_or_else(|| trimmed_line.parse::<u8>().unwrap());
            byte_code.push(opcode);
        } else {
            let letter_value = to_letter_value(trimmed_line.split(':').skip(1).next().unwrap()).unwrap();
            constants.push(letter_value);
        }
    }

    Some(ByteCodeData { byte_code, constants })
}
