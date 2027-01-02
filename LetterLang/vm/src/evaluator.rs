use crate::letter_value::*;
use crate::letter_stack::LetterStack;
use crate::eval_err::EvaluationErr;
use crate::byte_code::*;

use std::collections::HashMap;
use std::sync::{LazyLock, Arc};

pub struct Evaluator<'a> {
    pub byte_code: Vec<&'a u8>,
    pub constant_pool: Vec<LetterValue>,
    pub stack: LetterStack,
}

type CmpFn<T> = fn(&T, &T) -> bool;

fn make_ops_map<T: PartialOrd>() -> HashMap<LetterComparison, CmpFn<T>> {
    HashMap::from([
        (LetterComparison::Greater,      (|op1, op2| op1 > op2) as CmpFn<T>),
        (LetterComparison::Less,         (|op1, op2| op1 < op2) as CmpFn<T>),
        (LetterComparison::GreaterEqual, (|op1, op2| op1 >= op2) as CmpFn<T>),
        (LetterComparison::LessEqual,    (|op1, op2| op1 <= op2) as CmpFn<T>),
        (LetterComparison::Equal,        (|op1, op2| op1 == op2) as CmpFn<T>),
        (LetterComparison::NotEqual,     (|op1, op2| op1 != op2) as CmpFn<T>),
    ])
}

static COMPARISON_FUNCTIONS_I64: LazyLock<HashMap<LetterComparison, CmpFn<i64>>> = LazyLock::new(make_ops_map);
static COMPARISON_FUNCTIONS_STR: LazyLock<HashMap<LetterComparison, CmpFn<Arc<str>>>> = LazyLock::new(make_ops_map);

impl<'a> Evaluator<'a> {
    pub fn eval(&mut self) -> Result<LetterValue, EvaluationErr> {
        if self.byte_code.is_empty() { return Ok(LetterValue::None) }

        // the instruction counter
        let mut ic = 0;

        loop {
            let opcode: &u8 = self.byte_code[ic];
            let Some(opcode) = u8_to_opcode(opcode) else {
                return Err(EvaluationErr::InvalidOpcode(*opcode));
            };
            dbg!(&opcode);

            ic += 1;
            match opcode {
                Opcode::Halt  => {
                    let result = self.stack.pop();

                    if let Err(EvaluationErr::StackUnderflow(_)) = result {
                        return Ok(LetterValue::None);
                    } else {
                        return result;
                    }
                },
                Opcode::Const => {
                    let constant_index = self.byte_code[ic];
                    let constant = &self.constant_pool[*constant_index as usize];

                    self.stack.push(&constant)?;
                    ic += 1;
                },
                Opcode::Add  => {
                    let (v1, v2) = self.pop_binop()?;

                    if let Some(n1) = as_lnumber(&v1) && let Some(n2) = as_lnumber(&v2) {
                        self.binary_op_number(n1, n2, |op1, op2| op1 + op2)?;
                    } else if let Some(s1) = as_lstring(&v1) && let Some(s2) = as_lstring(&v2) {
                        self.str_append(s1, s2)?;
                    } else {
                        return Err(EvaluationErr::InvalidBinaryOperands(v1, v2))
                    }
                }
                Opcode::Sub  => { self.eval_numbers(|op1, op2| op1 - op2)?; }
                Opcode::Mult => { self.eval_numbers(|op1, op2| op1 * op2)?; }
                Opcode::Div  => { self.eval_numbers(|op1, op2| op1 / op2)?; }
                Opcode::Compare => {
                    let comp_opcode = self.byte_code[ic];
                    let Ok(comparison_op) = LetterComparison::try_from(*comp_opcode) else {
                        return Err(EvaluationErr::InvalidComparisonOpcode(*comp_opcode));
                    };
                    let (v1, v2) = self.pop_binop()?;

                    if let Some(n1) = as_lnumber(&v1) && let Some(n2) = as_lnumber(&v2) {
                        let comparison_function = COMPARISON_FUNCTIONS_I64.get(&comparison_op).unwrap();
                        self.binary_op_relation(&n1, &n2, comparison_function)?;
                    } else if let Some(s1) = as_lstring(&v1) && let Some(s2) = as_lstring(&v2) {
                        let comparison_function = COMPARISON_FUNCTIONS_STR.get(&comparison_op).unwrap();
                        self.binary_op_relation(s1, s2, comparison_function)?;
                    } else {
                        return Err(EvaluationErr::InvalidBinaryOperands(v1, v2))
                    }

                    ic += 1;
                }
                Opcode::JumpIfFalse => {
                    let Some(cond) = self.stack.pop()?.as_lbool() else {
                        return Err(EvaluationErr::NotABool);
                    };

                    if !cond {
                        ic = *self.byte_code[ic] as usize;
                    } else {
                        ic += 1;
                    }
                }
                Opcode::Jump => {
                    ic = *self.byte_code[ic] as usize;
                }
            }
        };
    }

    fn binary_op_number<F>(&mut self, v1: i64, v2: i64, f: F) -> Result<LetterValue, EvaluationErr>
        where F: FnOnce(i64, i64) -> i64
    {
        let result = LetterValue::Number(f(v1, v2));
        self.stack.push(&result)?;
        Ok(result)
    }

    fn binary_op_relation<T: PartialOrd>(&mut self, v1: &T, v2: &T, f: &CmpFn<T>) -> Result<LetterValue, EvaluationErr> {
        let result = LetterValue::Boolean(f(v1, v2));
        self.stack.push(&result)?;
        Ok(result)
    }

    fn eval_numbers<F>(&mut self, f: F) -> Result<LetterValue, EvaluationErr>
        where F: FnOnce(i64, i64) -> i64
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
