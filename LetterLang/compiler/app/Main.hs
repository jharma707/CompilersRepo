{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import qualified Backend.LetterVm as VM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.Text.Encoding as TE
import qualified Data.Text as T

import Parser
import Backend.ByteCode
import Backend.LetterValue
import Utils.Word8

import Control.Arrow
import Data.Int

main :: IO ()
main = case parseLetter "if (\"hello\" == \"helloWorld\") { 4; }" of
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
encodeLetterValue (VNum n)    = B.word8 (0x01) <> (int64ByteCode n)
encodeLetterValue (VString s)
  =  B.word8 (0x02)
  <> (int64ByteCode (T.length s))
  <> (TE.encodeUtf8Builder s)
encodeLetterValue (VBool b)   = TE.encodeUtf8Builder ""
encodeLetterValue VNone       = TE.encodeUtf8Builder ""

toByteString :: B.Builder -> BS.ByteString
toByteString = B.toLazyByteString >>> BS.toStrict

sectionSize :: BS.ByteString -> B.Builder
sectionSize = BS.length >>> fromIntegral >>> B.int8

int64ByteCode :: (Integral i) => i -> B.Builder
int64ByteCode n = B.int64BE $ (fromIntegral n :: Int64)
