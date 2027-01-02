{-# LANGUAGE OverloadedStrings #-}

module Backend.ByteCode where

import Utils.Word8

import Data.Word (Word8)
import TextShow

data Opcode
  = Halt
  | Const
  | Add
  | Sub
  | Mult
  | Div
  | Compare
  | JumpIfFalse
  | Jump
  | ConstIndex Word8
  | CompareOp Word8
  | JumpAddr Word8
  deriving (Show, Eq)

instance TextShow Opcode where
  showb Halt            = fromText "HALT"
  showb Const           = fromText "CONST"
  showb Add             = fromText "ADD"
  showb Sub             = fromText "SUB"
  showb Mult            = fromText "MULT"
  showb Div             = fromText "DIV"
  showb Compare         = fromText "COMPARE"
  showb JumpIfFalse     = fromText "JUMP_IF_FALSE"
  showb Jump            = fromText "JUMP"
  showb (ConstIndex w)  = showb w
  showb (CompareOp i)   = showb i
  showb (JumpAddr addr) = showb addr

instance ToWord8 Opcode where
  toWord8 Halt            = 0x00
  toWord8 Const           = 0x01
  toWord8 Add             = 0x02
  toWord8 Sub             = 0x03
  toWord8 Mult            = 0x04
  toWord8 Div             = 0x05
  toWord8 Compare         = 0x06
  toWord8 JumpIfFalse     = 0x07
  toWord8 Jump            = 0x08
  toWord8 (ConstIndex i)  = i
  toWord8 (CompareOp op)  = op
  toWord8 (JumpAddr addr) = addr

data ByteCodeInstr = ByteCodeInstr
  { op   :: Opcode
  , addr :: Word8
  } deriving (Show)

type ByteCode = [ByteCodeInstr]
