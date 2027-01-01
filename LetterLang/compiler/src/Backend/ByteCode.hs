{-# LANGUAGE OverloadedStrings #-}

module Backend.ByteCode where

import TextShow

data ByteCodeOp
  = Const
  | ConstIndex Int
  | Add
  | Sub
  | Mult
  | Div
  | Compare
  | CompareOp Int
  | Jump
  | JumpIfFalse
  | JumpAddr Int
  | Halt
  deriving (Show, Eq)

instance TextShow ByteCodeOp where
  showb Const           = fromText "CONST"
  showb (ConstIndex w)  = showb w
  showb Add             = fromText "ADD"
  showb Sub             = fromText "SUB"
  showb Mult            = fromText "MULT"
  showb Div             = fromText "DIV"
  showb Compare         = fromText "COMPARE"
  showb (CompareOp i)   = showb i
  showb Jump            = fromText "JUMP"
  showb JumpIfFalse     = fromText "JUMP_IF_FALSE"
  showb (JumpAddr addr) = showb addr
  showb Halt            = fromText "HALT"

data ByteCodeInstr = ByteCodeInstr
  { op   :: ByteCodeOp
  , addr :: Int
  } deriving (Show)

type ByteCode = [ByteCodeInstr]
