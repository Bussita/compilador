-- | Representación intermedia de la conversión de clausuras.
module IR where

import Lang (Name, Const, BinaryOp)

-- | Tipos de representación.  IrValue es la palabra uniforme que cruza
-- las llamadas y se almacena en los campos de pares y clausuras.
data IrTy = IrInt | IrClo | IrFunTy | IrPairTy | IrUnitTy | IrValue
  deriving (Eq, Show)

data Ir
  = IrVar Name
  | IrGlobal Name
  | IrCall Ir [Ir] IrTy
  | IrConst Const
  | IrPrint String Ir
  | IrBinaryOp BinaryOp Ir Ir
  | IrLet Name IrTy Ir Ir
  | IrIfZ Ir Ir Ir IrTy
  | MkClosure Name [Ir]
  | IrAccess Ir IrTy Int
  | IrUnit
  | IrPair Ir Ir
  | IrFst Ir
  | IrSnd Ir
  | IrPack IrTy Ir
  | IrUnpack IrTy Ir
  deriving Show

data IrDecl
  = IrFun { irDeclName :: Name
          , irRetTy :: IrTy
          , irDeclArgs :: [(Name, IrTy)]
          , irDeclBody :: Ir
          }
  | IrVal { irDeclName :: Name
          , irDeclTy :: IrTy
          , irDeclDef :: Ir
          }
  deriving Show

newtype IrDecls = IrDecls { irDecls :: [IrDecl] }

instance Show IrDecls where
  show (IrDecls ds) = unlines (map show ds)
