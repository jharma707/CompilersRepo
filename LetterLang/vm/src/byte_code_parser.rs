use crate::letter_value::{LetterValue, letter_string_value};

use std::array::TryFromSliceError;
use std::str::from_utf8;

#[derive(Debug)]
pub struct ByteCodeData {
    pub byte_code: Vec<u8>,
    pub constants: Vec<LetterValue>,
}

#[repr(u8)]
enum TypeTag {
    Number,
    Str,
}

pub fn parse_byte_code(byte_code: &Vec<u8>) -> Option<ByteCodeData> {
    let mut i = 1;

    let constants_section_size = byte_code[0];
    let end_constants_section = 1 + (constants_section_size as usize);
    let mut constants: Vec<LetterValue> = vec![];

    // parse constants section
    loop {
        if i == end_constants_section { break; }

        let type_tag = byte_code[i]; i += 1;

        match type_tag_to_type(type_tag)? {
            TypeTag::Number => {
                let number_bytes = &byte_code[i..(i + 8)];
                let Ok(letter_number) = to_i64(number_bytes) else { return None; };

                constants.push(LetterValue::Number(letter_number));
                i += 8;
            }
            TypeTag::Str => {
                let Ok(str_size) = to_u64(&byte_code[i..(i + 8)]) else { return None; };
                i += 8;

                let Ok(letter_str) = from_utf8(&byte_code[i..(i + (str_size as usize))]) else { return None; };
                constants.push(letter_string_value(letter_str));
                i += str_size as usize;
            }
        }
    }

    let opcodes_section_size = byte_code[i]; i += 1;
    let end_opcodes_section  = i + (opcodes_section_size as usize);
    let mut opcodes: Vec<u8> = Vec::with_capacity(opcodes_section_size as usize);

    // parse opcodes section
    loop {
        if i == end_opcodes_section { break; }
        opcodes.push(byte_code[i]);
        i += 1;
    }

    Some(ByteCodeData { byte_code: opcodes, constants })
}

fn to_i64(bytes: &[u8]) -> Result<i64, TryFromSliceError> {
    let bytes: [u8; 8] = bytes.try_into()?;
    Ok(i64::from_be_bytes(bytes))
}

fn to_u64(bytes: &[u8]) -> Result<u64, TryFromSliceError> {
    let bytes: [u8; 8] = bytes.try_into()?;
    Ok(u64::from_be_bytes(bytes))
}

fn type_tag_to_type(tag: u8) -> Option<TypeTag> {
    match tag {
        1 => Some(TypeTag::Number),
        2 => Some(TypeTag::Str),
        _ => None,
    }
}
