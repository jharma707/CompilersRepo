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
  | Halt
  deriving (Show, Eq)

type ByteCode = [ByteCodeOp]

instance TextShow ByteCodeOp where
  showb Const          = fromText "CONST"
  showb (ConstIndex w) = showb w
  showb Add            = fromText "ADD"
  showb Sub            = fromText "SUB"
  showb Mult           = fromText "MULT"
  showb Div            = fromText "DIV"
  showb Compare        = fromText "COMPARE"
  showb (CompareOp i)  = showb i
  showb Halt           = fromText "HALT"
