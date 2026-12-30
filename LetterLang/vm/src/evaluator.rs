use crate::letter_value::*;
use crate::letter_stack::LetterStack;
use crate::eval_err::EvaluationErr;
use crate::byte_code::*;

pub struct Evaluator {
    pub byte_code: Vec<u8>,
    pub constant_pool: Vec<LetterValue>,
    pub stack: LetterStack,
}

impl Evaluator {
    pub fn eval(&mut self) -> Result<LetterValue, EvaluationErr> {
        if self.byte_code.is_empty() { return Ok(LetterValue::None) }

        // the instruction counter
        let mut ic = 0;

        loop {
            let opcode = self.byte_code[ic]; // TODO: make a READ_BYTE macro
            let opcode_name = opcode_to_name(opcode).unwrap();
            dbg!(opcode_name);

            ic = ic + 1;
            match opcode {
                OP_HALT  => { return self.stack.pop(); },
                OP_CONST => {
                    let constant_index = self.byte_code[ic];
                    let constant = &self.constant_pool[constant_index as usize];

                    self.stack.push(&constant)?;
                    ic = ic + 1;
                },
                OP_ADD  => {
                    let (v1, v2) = self.pop_binop()?;

                    if let Some(n1) = as_lnumber(&v1) && let Some(n2) = as_lnumber(&v2) {
                        self.binary_op_number(n1, n2, |op1, op2| op1 + op2)?;
                    } else if let Some(s1) = as_lstring(&v1) && let Some(s2) = as_lstring(&v2) {
                        self.str_append(s1, s2)?;
                    } else {
                        return Err(EvaluationErr::InvalidBinaryOperands(v1, v2))
                    }
                }
                OP_SUB  => { self.eval_numbers(|op1, op2| op1 - op2)?; }
                OP_MULT => { self.eval_numbers(|op1, op2| op1 * op2)?; }
                OP_DIV  => { self.eval_numbers(|op1, op2| op1 / op2)?; }
                _       => return Err(EvaluationErr::InvalidOpCode(opcode)),
            }
        };
    }

    fn binary_op_number<F>(&mut self, v1: i32, v2: i32, f: F) -> Result<LetterValue, EvaluationErr>
        where F: FnOnce(i32, i32) -> i32
    {
        let result = LetterValue::Number(f(v1, v2));
        self.stack.push(&result)?;
        Ok(result)
    }

    fn eval_numbers<F>(&mut self, f: F) -> Result<LetterValue, EvaluationErr>
        where F: FnOnce(i32, i32) -> i32
    {
        let (v1, v2) = self.pop_binop()?;

        if let Some(n1) = as_lnumber(&v1) && let Some(n2) = as_lnumber(&v2) {
            return self.binary_op_number(n1, n2, f);
        } else {
            return Err(EvaluationErr::InvalidBinaryOperands(v1, v2))
        }
    }

    fn str_append(&mut self, v1: &str, v2: &str) -> Result<LetterValue, EvaluationErr> {
        let result = letter_string_value(&format!("{}{}", v1, v2));
        self.stack.push(&result)?;
        Ok(result)
    }

    fn pop_binop(&mut self) -> Result<(LetterValue, LetterValue), EvaluationErr> {
        let v2 = self.stack.pop()?;
        let v1 = self.stack.pop()?;
        Ok((v1, v2))
    }
}
