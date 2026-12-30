module Backend.LetterVm ( astToByteCode , ConstantPool , Env) where

import Ast
import Backend.ByteCode

import qualified Data.Text as T
import Backend.LetterValue
import Control.Arrow
import Data.Tuple
import Data.Word

type Env = [(T.Text, LetterValue)]
type ConstantPool = [(Word8, LetterValue)]

data ByteCodeData = ByteCodeData
  { constants :: ConstantPool
  , byteCode  :: ByteCode
  } deriving (Show)

astToByteCode :: LetterAst -> Env -> ByteCodeData
astToByteCode ast env = compile ast env $ ByteCodeData { constants = [], byteCode = [] } where
  compile (LetterProgram p) env bcd        = compile p env bcd
  compile (LetterNumber n) _ bcd           = byteCodeWithVal (VNum n) bcd
  compile (LetterString s) _ bcd           = byteCodeWithVal (VString s) bcd
  compile (LetterStatements stmts) env bcd = foldl (\acc stmt -> compile stmt env acc) bcd stmts
  compile _ _ bcd = bcd

-- implementation is very slow (quadratic time).
-- TODO: use to a growable vector instead.
findConstant :: LetterValue -> ConstantPool -> Maybe Word8
findConstant v = fmap swap >>> lookup v

addConstant :: LetterValue -> ConstantPool -> ConstantPool
addConstant = helper 0 where
  helper i v (p:ps) = p : helper (i+1) v ps
  helper i v []     = [(fromIntegral i, v)]

byteCodeWithVal :: LetterValue -> ByteCodeData -> ByteCodeData
byteCodeWithVal v bcd =
   case findConstant v (constants bcd) of
      Nothing ->
        let newConstants = addConstant v (constants bcd)
         in bcd
           { constants = newConstants
           , byteCode  = byteCode bcd ++ [Const, ConstIndex $ fromIntegral $ (length newConstants - 1)]
           }
      Just i  -> bcd { byteCode = byteCode bcd ++ [Const, ConstIndex i] }
