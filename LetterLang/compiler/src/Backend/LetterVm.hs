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
import Data.Maybe
import Data.Word (Word8)

type Env = [(T.Text, LetterValue)]
type ConstantPool = [(Word8, LetterValue)]

data ByteCodeData = ByteCodeData
  { constants :: ConstantPool
  , byteCode  :: ByteCode
  } deriving (Show)

astToByteCode :: LetterAst -> Env -> ByteCodeData
astToByteCode ast env = reverseBcd $ compile ast env $ emptyBcd where
  compile (LetterProgram p) env bcd           = addInstrs [Halt] $ compile p env bcd
  compile (LetterNumber n) _ bcd              = byteCodeWithVal (VNum n) bcd
  compile (LetterString s) _ bcd              = byteCodeWithVal (VString s) bcd
  compile (LetterStatements stmts) env bcd    = foldl (\acc stmt -> compile stmt env acc) bcd stmts
  compile (LetterBlock stmts) env bcd         = foldl (\acc stmt -> compile stmt env acc) bcd stmts
  compile (LetterBinaryExpr op e1 e2) env bcd =
    let bcd'  = compile e1 env bcd
        bcd'' = compile e2 env bcd'
     in withBinOp op bcd''
  compile (LetterIfStatement cond consq maybeAlt) env bcd =
    let bcd'   = addInstrs [JumpIfFalse, JumpAddr 0] $ compile cond env bcd
        bcd''  = addInstrs [Jump, JumpAddr 0] $ compile consq env bcd'
        bcd''' = fromMaybe bcd'' $ (\alt -> compile alt env bcd'') <$> maybeAlt

        getJumpAddr (x:_) = addr x
        nextAddr []    = 0
        nextAddr (x:_) = addr x + 1

        -- instructions to patch and instructions to jump to
        jumpAddr  = getJumpAddr $ byteCode bcd'
        jumpAddr' = getJumpAddr $ byteCode bcd''
        jumpDest  = nextAddr $ byteCode bcd'' -- jump to alt
        jumpDest' = nextAddr $ byteCode bcd''' -- jump after alt
     in bcd'''
       { byteCode = patchJumpAddrs [(jumpAddr',jumpDest'),(jumpAddr,jumpDest)] (byteCode bcd''') }
  compile _ _ bcd = bcd

findConstant :: LetterValue -> ConstantPool -> Maybe Word8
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
withBinOp op = addInstrs (binaryOpToByteCode op)

addInstrs :: [Opcode] -> ByteCodeData -> ByteCodeData
addInstrs ops bcd@(ByteCodeData { constants = _, byteCode = [] }) =
  bcd { byteCode = reverse $ zipWith ByteCodeInstr ops [0..] }
addInstrs ops bcd@(ByteCodeData { constants = _, byteCode = bc@(x:_) }) =
  bcd { byteCode = (reverse $ zipWith ByteCodeInstr ops [(addr x + 1)..]) ++ bc }

binaryOpToByteCode :: BinaryOp -> [Opcode]
binaryOpToByteCode Plus      = [Add]
binaryOpToByteCode Minus     = [Sub]
binaryOpToByteCode Multiply  = [Mult]
binaryOpToByteCode Divide    = [Div]
binaryOpToByteCode Greater   = [Compare, CompareOp 0x00]
binaryOpToByteCode Less      = [Compare, CompareOp 0x01]
binaryOpToByteCode LessEq    = [Compare, CompareOp 0x02]
binaryOpToByteCode GreaterEq = [Compare, CompareOp 0x03]
binaryOpToByteCode Equality  = [Compare, CompareOp 0x04]
binaryOpToByteCode NotEqual  = [Compare, CompareOp 0x05]
binaryOpToByteCode _         = error "Binary operator is not mapped to byte code"

byteCodeWithVal :: LetterValue -> ByteCodeData -> ByteCodeData
byteCodeWithVal v bcd =
   case findConstant v (constants bcd) of
      Nothing ->
        let newConstants = addConstant v (constants bcd)
         in addInstrs [Const, ConstIndex $ fst $ head newConstants] $ bcd { constants = newConstants }
      Just i  -> addInstrs [Const, ConstIndex i] bcd

-- invariants:
-- * address pairs must be in descending order
-- * input byte code must be in reverse order
patchJumpAddrs :: [(Word8, Word8)] -> ByteCode -> ByteCode
patchJumpAddrs addrPairs@((ja,d):ps) (bci:bcis)
 | addr bci == ja = (bci { op = JumpAddr d }) : patchJumpAddrs ps bcis
 | otherwise      = bci : patchJumpAddrs addrPairs bcis
patchJumpAddrs [] bcis = bcis
patchJumpAddrs _ []    = []
