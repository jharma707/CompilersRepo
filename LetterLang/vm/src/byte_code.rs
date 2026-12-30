pub const OP_HALT:  u8 = 0;
pub const OP_CONST: u8 = 1;
pub const OP_ADD:   u8 = 2;
pub const OP_SUB:   u8 = 3;
pub const OP_MULT:  u8 = 4;
pub const OP_DIV:   u8 = 5;

pub fn opcode_to_name(opcode: u8) -> Option<&'static str> {
    match opcode {
        0 => Some("Halt"),
        1 => Some("Const"),
        2 => Some("Add"),
        3 => Some("Sub"),
        4 => Some("Mult"),
        5 => Some("Div"),
        _ => None,
    }
}

pub fn name_to_opcode(name: &str) -> Option<u8> {
    match name {
        "Halt"  => Some(OP_HALT),
        "Const" => Some(OP_CONST),
        "Add"   => Some(OP_ADD),
        "Sub"   => Some(OP_SUB),
        "Mult"  => Some(OP_MULT),
        "Div"   => Some(OP_DIV),
        _       => None,
    }
}
