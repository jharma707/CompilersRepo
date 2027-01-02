mod evaluator;
mod letter_value;
mod letter_stack;
mod eval_err;
mod byte_code;
mod byte_code_parser;

use self::byte_code_parser::{parse_byte_code};
use self::evaluator::*;
use self::letter_stack::LetterStack;
use self::letter_value::*;
use self::eval_err::EvaluationErr::*;

use std::env;
use std::fs;
use std::io;

fn main() -> io::Result<()> {
    let args: Vec<String> = env::args().collect();
    if args.len() != 2 {
        panic!("Argument to VM must contain a file to execute.");
    }

    let byte_code_file: Vec<u8> = fs::read(&args[1])?;
    let byte_code_data = parse_byte_code(&byte_code_file).unwrap();

    let mut evaluator = Evaluator {
        byte_code: byte_code_data.byte_code,
        constant_pool: byte_code_data.constants,
        stack: LetterStack::new(),
    };

    let value = evaluator.eval();
    match value {
        Ok(LetterValue::Number(i)) => println!("{i}"),
        Ok(LetterValue::Boolean(b)) => println!("{b}"),
        Ok(LetterValue::Object(o)) => println!("{}", *o),
        Ok(LetterValue::None) => print!(""),
        Err(StackOverflow(msg)) | Err(StackUnderflow(msg)) => panic!("{msg}"),
        Err(InvalidOpcode(opcode)) => panic!("Invalid opcode {}", opcode),
        Err(InvalidBinaryOperands(op1, op2)) => panic!("Invalid binary operands {:?} and {:?}", op1, op2),
        Err(InvalidComparisonOpcode(opcode)) => panic!("Unknown comparison opcode {}", opcode),
        Err(NotABool) => panic!("Not a boolean"),
    }

    Ok(())
}
