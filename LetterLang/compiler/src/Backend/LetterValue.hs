{-# LANGUAGE OverloadedStrings #-}

module Backend.LetterValue where

import qualified Data.Text as T
import TextShow

data LetterValue
  = VNum    Integer
  | VString T.Text
  | VNone
  deriving (Eq, Show)

instance TextShow LetterValue where
  showb (VNum i)    = showb i
  showb (VString t) = showb t
  showb VNone       = showb ("" :: T.Text)
