mod evaluator;
mod letter_value;
mod letter_stack;
mod eval_err;
mod byte_code;

use self::byte_code::*;
use self::evaluator::*;
use self::letter_stack::LetterStack;
use self::letter_value::*;
use self::eval_err::EvaluationErr::*;

fn main() {
    let mut evaluator = Evaluator {
        byte_code: vec![OP_CONST, 0, OP_CONST, 1, OP_ADD, OP_HALT], // TODO: turn into a byte code parser
        constant_pool: vec![
            letter_string_value("Hello, "),
            letter_string_value("world!"),
        ],
        stack: LetterStack::new(),
    };

    let value = evaluator.eval();
    match value {
        Ok(LetterValue::Number(i)) => println!("{i}"),
        Ok(LetterValue::Object(o)) => println!("{}", *o),
        Ok(LetterValue::None) => println!("None"),
        Err(StackOverflow(msg)) | Err(StackUnderflow(msg)) => panic!("{msg}"),
        Err(InvalidOpCode(opcode)) => panic!("Invalid opcode {}", opcode),
        Err(InvalidBinaryOperands(op1, op2)) => panic!("Invalid binary operands {:?} and {:?}", op1, op2),
    }
}
