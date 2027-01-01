{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified TextBuilder as TB

import Parser
import Backend.ByteCode
import Backend.LetterVm
-- import Printers.SExpr

import Control.Arrow
import Data.Function
import TextShow

main :: IO ()
main = case parseLetter "if (3 == 4) { 4; }" of
         (Left err) -> print err
         (Right res) -> TIO.putStr $ emitCode $ astToByteCode res []

emitCode :: ByteCodeData -> T.Text
emitCode bcd = TB.toText $
     TB.text "constants:\n"
  <> formatConstants (constants bcd)
  <> TB.text "\n\ncode:\n"
  <> TB.intercalateMap newline (op >>> toBuilder >>> (indent <>)) (byteCode bcd)
  <> newline

formatConstants :: ConstantPool -> TB.TextBuilder
formatConstants = TB.intercalateMap newline constantline where
  constantline c = indent <> (fst c & toBuilder) <> colon <> (snd c & toBuilder)

toBuilder :: (TextShow a) => a -> TB.TextBuilder
toBuilder = showt >>> TB.text

indent :: TB.TextBuilder
indent = TB.text "  "

newline :: TB.TextBuilder
newline = TB.text "\n"

colon :: TB.TextBuilder
colon = TB.text ":"
