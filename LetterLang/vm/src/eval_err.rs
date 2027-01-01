use crate::letter_value::LetterValue;

#[derive(Debug)]
pub enum EvaluationErr {
    StackOverflow(&'static str),
    StackUnderflow(&'static str),
    InvalidOpcode(u8),
    InvalidBinaryOperands(LetterValue, LetterValue),
    InvalidComparisonOpcode(u8),
    NotABool,
}
