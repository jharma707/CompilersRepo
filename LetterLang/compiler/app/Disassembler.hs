{-# LANGUAGE OverloadedStrings #-}

module Disassembler where

import qualified Data.Text as T
import qualified TextBuilder as TB

import Backend.ByteCode
import Backend.LetterVm

import Control.Arrow
import Formatting
import TextShow

disassemble :: ByteCodeData -> T.Text
disassemble bcd = TB.toText $
     TB.text "-------------- Disassembly main: --------------\n\n"
  <> TB.intercalateMap newline (formatByteCode (constants bcd)) (byteCode bcd)
  <> newline

formatByteCode :: ConstantPool -> ByteCodeInstr -> TB.TextBuilder
formatByteCode pool (ByteCodeInstr { op = Const, addr }) = toBuilder $
  format
    ( hexPad 4 % "    "
    % hexPad 2 % "    "
    % text % "            "
    % int % "(" % text % ")"
    )
    addr 1 (showb op) 0 "0"

hexPad width = Formatting.left 4 '0' %. hex

toBuilder :: (TextShow a) => a -> TB.TextBuilder
toBuilder = showt >>> TB.text

indent :: T.Text
indent = "   "

newline :: TB.TextBuilder
newline = TB.text "\n"
