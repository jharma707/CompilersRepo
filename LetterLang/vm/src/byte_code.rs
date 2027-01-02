#[repr(u8)]
#[derive(Debug, PartialEq, Eq)]
pub enum Opcode {
    Halt,
    Const,
    Add,
    Sub,
    Mult,
    Div,
    Compare,
    JumpIfFalse,
    Jump,
}

pub fn name_to_opcode(name: &str) -> Option<Opcode> {
    match name {
        "HALT"          => Some(Opcode::Halt),
        "CONST"         => Some(Opcode::Const),
        "ADD"           => Some(Opcode::Add),
        "SUB"           => Some(Opcode::Sub),
        "MULT"          => Some(Opcode::Mult),
        "DIV"           => Some(Opcode::Div),
        "COMPARE"       => Some(Opcode::Compare),
        "JUMP"          => Some(Opcode::Jump),
        "JUMP_IF_FALSE" => Some(Opcode::JumpIfFalse),
        _               => None,
    }
}

pub fn u8_to_opcode(v: &u8) -> Option<Opcode> {
    match v {
        0 => Some(Opcode::Halt),
        1 => Some(Opcode::Const),
        2 => Some(Opcode::Add),
        3 => Some(Opcode::Sub),
        4 => Some(Opcode::Mult),
        5 => Some(Opcode::Div),
        6 => Some(Opcode::Compare),
        7 => Some(Opcode::JumpIfFalse),
        8 => Some(Opcode::Jump),
        _ => None,
    }
}
