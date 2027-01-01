use std::sync::Arc;
use std::fmt;

#[derive(Debug, Clone, Default)]
pub enum LetterValue {
    #[default]
    None,
    Number(i32), // TODO: make this a mathematical integer as parsed by the Haskell frontend
    Boolean(bool),
    Object(Box<LetterObject>),
}

#[derive(Debug, Clone)]
pub enum LetterObject {
    LString(Arc<str>),
}

impl fmt::Display for LetterObject {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> Result<(), fmt::Error> {
        match self {
            LetterObject::LString(string) => string.fmt(f),
        }
    }
}

#[repr(u8)]
#[derive(Debug, Eq, Hash, PartialEq)]
pub enum LetterComparison {
    Greater      = 0,
    Less         = 1,
    LessEqual    = 2,
    GreaterEqual = 3,
    Equal        = 4,
    NotEqual     = 5,
}

impl TryFrom<u8> for LetterComparison {
    type Error = u8;

    fn try_from(opcode: u8) -> Result<Self, Self::Error> {
        match opcode {
            0 => Ok(LetterComparison::Greater),
            1 => Ok(LetterComparison::Less),
            2 => Ok(LetterComparison::LessEqual),
            3 => Ok(LetterComparison::GreaterEqual),
            4 => Ok(LetterComparison::Equal),
            5 => Ok(LetterComparison::NotEqual),
            _ => Err(opcode),
        }
    }
}

// --------- helpers ---------

pub fn to_letter_value(s: &str) -> Option<LetterValue> {
    if let Ok(num) = s.parse::<i32>() {
        Some(LetterValue::Number(num))
    } else if s.starts_with("\"") && s.ends_with("\"") {
        Some(letter_string_value(s.strip_prefix("\"").unwrap().strip_suffix("\"").unwrap()))
    } else if let Ok(b) = s.parse::<bool>() {
        Some(LetterValue::Boolean(b))
    } else {
        None
    }
}

pub fn letter_string(s: &str) -> LetterObject {
    LetterObject::LString(Arc::from(s))
}

pub fn letter_object(o: LetterObject) -> LetterValue {
    LetterValue::Object(Box::new(o))
}

pub fn letter_string_value(s: &str) -> LetterValue {
    letter_object(letter_string(s))
}

pub fn as_lstring(v: &LetterValue) -> Option<&Arc<str>> {
    if let LetterValue::Object(r) = v &&
        let LetterObject::LString(s1) = r.as_ref() {
        Some(s1)
    } else {
        None
    }
}

pub fn as_lnumber(v: &LetterValue) -> Option<i32> {
    if let LetterValue::Number(i) = v {
        Some(*i)
    } else {
        None
    }
}

impl LetterValue {
    pub fn as_lbool(&self) -> Option<bool> {
        if let LetterValue::Boolean(b) = self {
            Some(*b)
        } else {
            None
        }
    }
}
