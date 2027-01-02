{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Text.Encoding as TE

import Parser
import Backend.ByteCode
import Backend.LetterValue
import qualified Backend.LetterVm as VM
import Utils.Word8

import Control.Arrow
import Data.Int

main :: IO ()
main = case parseLetter "if (3 == 4) { 4; }" of
         (Left err) -> print err
         (Right res) -> emitCode $ VM.astToByteCode res []

emitCode :: VM.ByteCodeData -> IO ()
emitCode bcd = do
  let rawDataBuilder = encodeByteCodeData bcd
  B.writeFile "main.letc" rawDataBuilder

encodeByteCodeData :: VM.ByteCodeData -> B.Builder
encodeByteCodeData bcd =
  let byteCode       = foldMap (B.word8 . toWord8 . op) (VM.byteCode bcd)
      byteCodeHeader = sectionSize (toByteString byteCode)

      -- TODO: only encode types that are encodable (VBool is not)
      constants       = foldMap (encodeLetterValue . snd) (VM.constants bcd)
      constantsHeader = sectionSize (toByteString constants)
   in constantsHeader
   <> constants
   <> byteCodeHeader
   <> byteCode

encodeLetterValue :: LetterValue -> B.Builder
encodeLetterValue (VNum n)    = B.word8 (0x01) <> (B.int64BE (fromIntegral n :: Int64))
encodeLetterValue (VString s) = B.word8 (0x02) <> (TE.encodeUtf8Builder s)
encodeLetterValue (VBool b)   = TE.encodeUtf8Builder ""
encodeLetterValue VNone       = TE.encodeUtf8Builder ""

toByteString :: B.Builder -> BS.ByteString
toByteString = B.toLazyByteString >>> BS.toStrict

sectionSize :: BS.ByteString -> B.Builder
sectionSize = BS.length >>> fromIntegral >>> B.int8
