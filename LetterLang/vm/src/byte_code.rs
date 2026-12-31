pub const OP_HALT:    u8 = 0;
pub const OP_CONST:   u8 = 1;
pub const OP_ADD:     u8 = 2;
pub const OP_SUB:     u8 = 3;
pub const OP_MULT:    u8 = 4;
pub const OP_DIV:     u8 = 5;
pub const OP_COMPARE: u8 = 6;

pub fn opcode_to_name(opcode: u8) -> Option<&'static str> {
    match opcode {
        OP_HALT    => Some("HALT"),
        OP_CONST   => Some("CONST"),
        OP_ADD     => Some("ADD"),
        OP_SUB     => Some("SUB"),
        OP_MULT    => Some("MULT"),
        OP_DIV     => Some("DIV"),
        OP_COMPARE => Some("COMPARE"),
        _          => None,
    }
}

pub fn name_to_opcode(name: &str) -> Option<u8> {
    match name {
        "HALT"    => Some(OP_HALT),
        "CONST"   => Some(OP_CONST),
        "ADD"     => Some(OP_ADD),
        "SUB"     => Some(OP_SUB),
        "MULT"    => Some(OP_MULT),
        "DIV"     => Some(OP_DIV),
        "COMPARE" => Some(OP_COMPARE),
        _         => None,
    }
}
