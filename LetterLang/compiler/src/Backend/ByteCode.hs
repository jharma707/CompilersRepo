{-# LANGUAGE OverloadedStrings #-}

module Backend.ByteCode where

import Data.Word
import Data.Text
import TextShow

data ByteCodeOp
  = Const
  | ConstIndex Word8
  | Add
  | Sub
  | Mult
  | Div
  | Halt
  deriving (Show, Eq)

type ByteCode = [ByteCodeOp]

instance TextShow ByteCodeOp where
  showb Const          = showb ("CONST" :: Text)
  showb (ConstIndex w) = showb w
  showb Add            = showb ("ADD" :: Text)
  showb Sub            = showb ("SUB" :: Text)
  showb Mult           = showb ("MULT" :: Text)
  showb Div            = showb ("DIV" :: Text)
  showb Halt           = showb ("HALT" :: Text)
