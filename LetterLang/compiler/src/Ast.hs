module Ast where

import Data.Text

data LetterAst
  = LetterProgram             LetterAst
  | LetterNumber              Integer
  | LetterString              Text
  | LetterBool                Bool
  | LetterNull
  | LetterStatements          [LetterAst]
  | LetterBlock               [LetterAst]
  | LetterEmptyStatement
  | LetterReturnStatement     (Maybe LetterAst)
  | LetterBinaryExpr          BinaryOp LetterAst LetterAst
  | LetterUnaryExpr           UnaryOp LetterAst
  | LetterMemberExpr          Bool LetterAst LetterAst
  | LetterCallExpr            LetterAst [LetterAst]
  | LetterThisExpr
  | LetterLambdaExpr          [LetterAst] LetterAst
  | LetterSuper
  | LetterNew                 LetterAst [LetterAst]
  | LetterAssign              LetterAst LetterAst
  | LetterIncrement           LetterAst
  | LetterIdentifier          Text
  | LetterLetDeclaration      [(LetterAst, Maybe LetterAst)]
  | LetterIfStatement         LetterAst LetterAst (Maybe LetterAst)
  | LetterWhileLoop           LetterAst LetterAst
  | LetterDoWhileLoop         LetterAst LetterAst
  | LetterForLoop             (Maybe LetterAst) (Maybe LetterAst) (Maybe LetterAst) LetterAst
  | LetterSequenceExpr        [LetterAst]
  | LetterFunctionDeclaration LetterAst [LetterAst] LetterAst
  | LetterConstructor         [LetterAst] LetterAst
  | LetterClassDeclaration    LetterAst [LetterAst] (Maybe LetterAst) (Maybe LetterAst)
  deriving (Show, Eq)

data BinaryOp
  = Plus | Minus | Multiply | Divide
  | Greater | GreaterEq | Less | LessEq
  | Equality | NotEqual | And | Or
  deriving (Eq)

data UnaryOp = Negative | Negation deriving (Eq)

instance Show BinaryOp where
  show Plus      = "+"
  show Minus     = "-"
  show Multiply  = "*"
  show Divide    = "/"
  show Greater   = ">"
  show GreaterEq = ">="
  show Less      = "<"
  show LessEq    = "<="
  show Equality  = "=="
  show NotEqual  = "!="
  show And       = "&&"
  show Or        = "||"

instance Show UnaryOp where
  show Negative = "-"
  show Negation = "!"
