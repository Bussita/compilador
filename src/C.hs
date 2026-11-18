-- | Generación de C11.  Cada subexpresión con trabajo se evalúa en un
-- temporario antes de emitir la siguiente; no se depende del orden de
-- evaluación de los argumentos de una llamada C.
module C (ir2C) where

import Control.Monad.State.Strict
import Data.Char (ord, isAsciiLower, isAsciiUpper)
import Data.List (intercalate)
import Numeric (showOct)
import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import IR
import Lang (Const(..), BinaryOp(..), Name)

type Gen = State Int

ty2C :: IrTy -> String
ty2C IrInt = "fd4_int"
ty2C IrClo = "clo"
ty2C IrFunTy = "fd4fun"
ty2C IrPairTy = "fd4_pair_ptr"
ty2C IrUnitTy = "fd4_unit"
ty2C IrValue = "fd4_value"

name :: Name -> String
name n = "fd4_user_" ++ concatMap escape n
  where
    escape c | isAsciiLower c || isAsciiUpper c = [c]
             | otherwise = "_" ++ show (ord c) ++ "_"

-- Tres dígitos octales por byte evitan que una secuencia escape absorba
-- dígitos del texto siguiente.  También preservan UTF-8 y NUL embebidos.
cString :: String -> String
cString s = '"' : concatMap byte (BS.unpack (T.encodeUtf8 (T.pack s))) ++ "\""
  where
    byte b = let digits = showOct b "" in '\\' : replicate (3 - length digits) '0' ++ digits

fresh :: Gen String
fresh = do
  n <- get
  put (n + 1)
  return ("fd4_tmp_" ++ show n)

bind :: IrTy -> [String] -> String -> Gen ([String], String)
bind ty statements expression = do
  x <- fresh
  return (statements ++ [ty2C ty ++ " " ++ x ++ " = " ++ expression ++ ";"], x)

field :: IrTy -> String
field IrInt = "nat"
field IrClo = "closure"
field IrPairTy = "pair"
field IrUnitTy = "unit"
field _ = error "IR: no se puede empaquetar un puntero a código"

unpack :: IrTy -> String -> String
unpack IrValue x = x
unpack ty x = "(" ++ x ++ ")." ++ field ty

indent :: [String] -> [String]
indent = map ("    " ++)

emit :: Ir -> Gen ([String], String)
emit (IrVar n) = return ([], name n)
emit (IrGlobal n) = return ([], name n)
emit (IrConst (CNat n)) = return ([], literal)
  where literal | n == minBound = "INTPTR_MIN"
                | otherwise = "((fd4_int)" ++ show n ++ ")"
emit IrUnit = return ([], "((fd4_unit)0)")
emit (IrBinaryOp op a b) = do
  (sa, va) <- emit a
  (sb, vb) <- emit b
  let operation = case op of Add -> "fd4_add"; Sub -> "fd4_sub"
  bind IrInt (sa ++ sb) (operation ++ "(" ++ va ++ ", " ++ vb ++ ")")
emit (IrPrint prefix t) = do
  (ss, v) <- emit t
  -- fwrite conserva incluso los NUL del literal; fd4_print imprime el
  -- número después de evaluar el argumento.
  let bytes = BS.length (T.encodeUtf8 (T.pack prefix))
      output = "fwrite(" ++ cString prefix ++ ", 1, " ++ show bytes ++ ", stdout);"
  bind IrInt (ss ++ [output]) ("fd4_print(\"\", " ++ v ++ ")")
emit (IrLet n ty rhs body) = do
  (sr, vr) <- emit rhs
  (sb, vb) <- emit body
  return (sr ++ [ty2C ty ++ " " ++ name n ++ " = " ++ vr ++ ";",
                "(void)" ++ name n ++ ";"] ++ sb, vb)
emit (IrIfZ condition yes no ty) = do
  (sc, vc) <- emit condition
  (sy, vy) <- emit yes
  (sn, vn) <- emit no
  result <- fresh
  return (sc ++ [ty2C ty ++ " " ++ result ++ ";", "if (" ++ vc ++ " == 0) {"]
          ++ indent (sy ++ [result ++ " = " ++ vy ++ ";"])
          ++ ["} else {"] ++ indent (sn ++ [result ++ " = " ++ vn ++ ";"]) ++ ["}"], result)
emit (MkClosure code captures) = do -- este es nuestro nombre como funcion (code)
  xs <- mapM emit captures
  let statements = concatMap fst xs
      values = map snd xs
      environment = if null values then "NULL" else "(fd4_value[]){" ++ intercalate ", " values ++ "}"
  bind IrClo statements ("fd4_mkclosure(" ++ name code ++ ", " ++ show (length values) ++ ", " ++ environment ++ ")")
emit (IrAccess closure ty index) = do
  (ss, v) <- emit closure
  let access | index == 0 && ty == IrFunTy = "(" ++ v ++ ")->code"
             | index > 0 = unpack ty ("(" ++ v ++ ")->env[" ++ show (index - 1) ++ "]")
             | otherwise = error "IR: acceso inválido a una clausura"
  bind ty ss access
emit (IrCall callee arguments ty) = do
  (sf, vf) <- emit callee
  xs <- mapM emit arguments
  bind ty (sf ++ concatMap fst xs) (unpack ty (vf ++ "(" ++ intercalate ", " (map snd xs) ++ ")"))
emit (IrPair a b) = do
  (sa, va) <- emit a
  (sb, vb) <- emit b
  bind IrPairTy (sa ++ sb) ("fd4_mkpair(" ++ va ++ ", " ++ vb ++ ")")
emit (IrFst t) = projection "fst" t
emit (IrSnd t) = projection "snd" t
emit (IrPack IrValue t) = emit t
emit (IrPack ty t) = do
  (ss, v) <- emit t
  bind IrValue ss ("(fd4_value){." ++ field ty ++ " = " ++ v ++ "}")
emit (IrUnpack IrValue t) = emit t
emit (IrUnpack ty t) = do
  (ss, v) <- emit t
  bind ty ss (unpack ty v)

projection :: String -> Ir -> Gen ([String], String)
projection component t = do
  (ss, v) <- emit t
  bind IrValue ss ("(" ++ v ++ ")->" ++ component)

-- de aca concluimos que el IrFun que hay que armar en convertClosure, lleva todos los parametros.
signature :: IrDecl -> String
signature (IrFun n ret args _) = ty2C ret ++ " " ++ name n ++ "(" ++ parameters ++ ")"
  where parameters = if null args then "void" else intercalate ", " [ty2C ty ++ " " ++ name x | (x,ty) <- args]
signature _ = error "IR: se esperaba una declaración de función"

function :: IrDecl -> [String]
function d@(IrFun _ _ args body) =
  let (ss, result) = evalState (emit body) 0
  in [signature d ++ " {"] ++ indent (["(void)" ++ name x ++ ";" | (x,_) <- args] ++ ss ++ ["return " ++ result ++ ";"]) ++ ["}", ""]
function _ = []

initialize :: [IrDecl] -> Gen [String]
initialize ds = fmap concat $ mapM one ds
  where
    one (IrVal n _ t) = do
      (ss, result) <- emit t
      return (ss ++ [name n ++ " = " ++ result ++ ";"])
    one _ = return []

ir2C :: IrDecls -> String
ir2C (IrDecls ds) = unlines $
  ["#include \"runtime.h\"", "#include <stdio.h>", ""]
  ++ [signature d ++ ";" | d@IrFun{} <- ds] -- aca se escriben signaturas de funciones
  ++ [ty2C ty ++ " " ++ name n ++ ";" | IrVal n ty _ <- ds] -- aca concluimos que IrVal son decl globales.
  ++ [""] ++ concatMap function ds
  ++ ["void fd4main(void) {"] ++ indent (evalState (initialize ds) 0) ++ ["}"]


{- 
fd4_int f();

globales


fd4_int f{

}
-}