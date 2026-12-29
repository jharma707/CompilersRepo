use std::sync::Arc;
use std::fmt;

#[derive(Debug, Clone, Default)]
pub enum LetterValue {
    #[default]
    None,
    Number(i32), // TODO: make this a mathematical integer as parsed by the Haskell frontend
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

pub fn letter_string(s: &str) -> LetterObject {
    LetterObject::LString(Arc::from(s))
}

pub fn letter_object(o: LetterObject) -> LetterValue {
    LetterValue::Object(Box::new(o))
}

pub fn letter_string_value(s: &str) -> LetterValue {
    letter_object(letter_string(s))
}
