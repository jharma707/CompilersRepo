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
  showb Halt           = fromText "HALT"
