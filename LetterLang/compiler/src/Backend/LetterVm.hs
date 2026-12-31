module Backend.LetterVm
  ( astToByteCode
  , ByteCodeData(..)
  , ConstantPool
  ) where

import Ast
import Backend.ByteCode

import qualified Data.Text as T
import Backend.LetterValue
import Control.Arrow
import Data.Tuple

type Env = [(T.Text, LetterValue)]
type ConstantPool = [(Int, LetterValue)]

data ByteCodeData = ByteCodeData
  { constants :: ConstantPool
  , byteCode  :: ByteCode
  } deriving (Show)

astToByteCode :: LetterAst -> Env -> ByteCodeData
astToByteCode ast env = reverseBcd $ compile ast env $ emptyBcd where
  compile (LetterProgram p) env bcd =
    let program = compile p env bcd
     in program { byteCode = Halt : byteCode program }
  compile (LetterNumber n) _ bcd                    = byteCodeWithVal (VNum n) bcd
  compile (LetterString s) _ bcd                    = byteCodeWithVal (VString s) bcd
  compile (LetterStatements stmts) env bcd          = foldl (\acc stmt -> compile stmt env acc) bcd stmts
  compile (LetterBinaryExpr op expr1 expr2) env bcd =
    let bcd'  = compile expr1 env bcd
        bcd'' = compile expr2 env bcd'
     in withBinOp op bcd''
  compile _ _ bcd = bcd

findConstant :: LetterValue -> ConstantPool -> Maybe Int
findConstant v = fmap swap >>> lookup v

addConstant :: LetterValue -> ConstantPool -> ConstantPool
addConstant v []     = [(0, v)]
addConstant v (p:ps) = (fst p + 1, v) : p : ps

emptyBcd :: ByteCodeData
emptyBcd = ByteCodeData { constants = [], byteCode = [] }

reverseBcd :: ByteCodeData -> ByteCodeData
reverseBcd bcd = ByteCodeData
  { constants = reverse $ constants bcd
  , byteCode  = reverse $ byteCode bcd
  }

withBinOp :: BinaryOp -> ByteCodeData -> ByteCodeData
withBinOp op bcd = bcd { byteCode = reverse (binaryOpToByteCode op) ++ byteCode bcd }

binaryOpToByteCode :: BinaryOp -> ByteCode
binaryOpToByteCode Plus      = [Add]
binaryOpToByteCode Minus     = [Sub]
binaryOpToByteCode Multiply  = [Mult]
binaryOpToByteCode Divide    = [Div]
binaryOpToByteCode Greater   = [Compare, CompareOp 0]
binaryOpToByteCode Less      = [Compare, CompareOp 1]
binaryOpToByteCode LessEq    = [Compare, CompareOp 2]
binaryOpToByteCode GreaterEq = [Compare, CompareOp 3]
binaryOpToByteCode Equality  = [Compare, CompareOp 4]
binaryOpToByteCode NotEqual  = [Compare, CompareOp 5]
binaryOpToByteCode _         = error "Binary operator is not mapped to byte code"

byteCodeWithVal :: LetterValue -> ByteCodeData -> ByteCodeData
byteCodeWithVal v bcd =
   case findConstant v (constants bcd) of
      Nothing ->
        let newConstants = addConstant v (constants bcd)
         in bcd
           { constants = newConstants
           , byteCode  = [ConstIndex $ fst $ head newConstants, Const] ++ byteCode bcd
           }
      Just i  -> bcd { byteCode = [ConstIndex i, Const] ++ byteCode bcd }
