{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Parser
import Printers.SExpr
import Backend.LetterVm

main :: IO ()
main = case parseLetter "3; \"hello, world\";" of
         (Left err) -> print err
         (Right res) -> print $ astToByteCode res []
