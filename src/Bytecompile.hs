{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE RecordWildCards #-}
{-|
Module      : Bytecompile
Description : Compila a bytecode. Ejecuta bytecode.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

Este módulo permite compilar módulos a la Macchina. También provee
una implementación de la Macchina para ejecutar el bytecode.
-}
module Bytecompile
  (Bytecode, runBC, bcWrite, bcRead, bytecompileModule, showBC, bytecompileModuleOptimizado)
 where

import Lang
import Runtime
import MonadFD4

import qualified Data.ByteString.Lazy as BS
import Data.Binary ( Word32, Binary(put, get), decode, encode )
import Data.Binary.Put ( putWord32le )
import Data.Binary.Get ( getWord32le, isEmpty )

import Data.List (intercalate)
import Data.Char

type Opcode = Int
type Bytecode = [Int]

type Env = [Val]

data Val = I Int | VUnit | VPair Val Val
          | Fun Env Bytecode | RA Env Bytecode
          deriving Show

newtype Bytecode32 = BC { un32 :: [Word32] }

{- Esta instancia explica como codificar y decodificar Bytecode de 32 bits -}
instance Binary Bytecode32 where
  put (BC bs) = mapM_ putWord32le bs
  get = go
    where go =
           do
            empty <- isEmpty
            if empty
              then return $ BC []
              else do x <- getWord32le
                      BC xs <- go
                      return $ BC (x:xs)

{- Estos sinónimos de patrón nos permiten escribir y hacer
pattern-matching sobre el nombre de la operación en lugar del código
entero, por ejemplo:

   f (CALL : cs) = ...

 Notar que si hubieramos escrito algo como
   call = 5
 no podríamos hacer pattern-matching con `call`.

 En lo posible, usar estos códigos exactos para poder ejecutar un
 mismo bytecode compilado en distintas implementaciones de la máquina.
-}
pattern NULL :: Int
pattern NULL     = 0
pattern RETURN :: Int
pattern RETURN   = 1
pattern CONST :: Int
pattern CONST    = 2
pattern ACCESS :: Int
pattern ACCESS   = 3
pattern FUNCTION :: Int
pattern FUNCTION = 4
pattern CALL :: Int
pattern CALL     = 5
pattern ADD :: Int
pattern ADD      = 6
pattern SUB :: Int
pattern SUB      = 7
pattern FIX :: Int
pattern FIX      = 9
pattern STOP :: Int
pattern STOP     = 10
pattern SHIFT :: Int
pattern SHIFT    = 11
pattern DROP :: Int
pattern DROP     = 12
pattern PRINT :: Int
pattern PRINT    = 13
pattern PRINTN :: Int
pattern PRINTN   = 14
pattern JUMP :: Int
pattern JUMP     = 15
pattern IFZ :: Int
pattern IFZ      = 16
pattern PAIR :: Int
pattern PAIR     = 17
pattern FST :: Int
pattern FST      = 18
pattern SND :: Int
pattern SND      = 19
pattern UNIT :: Int
pattern UNIT     = 20
pattern TAILCALL :: Int
pattern TAILCALL = 21


--función util para debugging: muestra el Bytecode de forma más legible.
showOps :: Bytecode -> [String]
showOps [] = []
showOps (CONST:n:cs) = ("CONST " ++ show n) : showOps cs
showOps (ACCESS:i:cs) = ("ACCESS " ++ show i) : showOps cs
showOps (FUNCTION:n:cs) = ("FUNCTION len=" ++ show n) : showOps cs
showOps (JUMP:n:cs) = ("JUMP off=" ++ show n) : showOps cs
showOps (IFZ:n:cs) = ("IFZ off=" ++ show n) : showOps cs
showOps (PRINT:cs) = case break (== NULL) cs of
  (msg, _:rest) -> ("PRINT " ++ show (bc2string msg)) : showOps rest
  _ -> ["PRINT sin terminador"]
showOps (op:cs) = name op : showOps cs
  where
    name RETURN = "RETURN"
    name CALL = "CALL"
    name ADD = "ADD"
    name SUB = "SUB"
    name FIX = "FIX"
    name STOP = "STOP"
    name SHIFT = "SHIFT"
    name DROP = "DROP"
    name PRINTN = "PRINTN"
    name PAIR = "PAIR"
    name FST = "FST"
    name SND = "SND"
    name UNIT = "UNIT"
    name TAILCALL = "TAILCALL"
    name n = show n

showBC :: Bytecode -> String
showBC = intercalate "; " . showOps

-- Compilar el termino cerrado, sin consultar las declaraciones globales.
-- Incluir todos los constructores de RTm: nucleo, Unit y pares.
bcc :: MonadFD4 m => RTm -> m Bytecode
bcc (RNat n) = return (CONST : [n])
bcc (RBinOp Add t u) = do 
                        c1 <- bcc t 
                        c2 <- bcc u 
                        return (c1 ++ c2 ++ [ADD])
bcc (RBinOp Sub t u) = do
                        c1 <- bcc t
                        c2 <- bcc u 
                        return (c1 ++ c2 ++ [SUB]) 
bcc (RV i) = return (ACCESS : [i])
bcc (RApp f e) = do 
                  cf <- bcc f
                  ca <- bcc e
                  return (cf ++ ca ++ [CALL])
bcc (RLam t)   = do
                  byteCode <- btt t
                  return ([FUNCTION] ++ [length byteCode ] ++ byteCode )
bcc (RLet t u) = do
                  c1 <- bcc t
                  c2 <- bcc u
                  return (c1 ++ [SHIFT] ++ c2 ++ [DROP])  
bcc (RFst t) = do
                c <- bcc t
                return (c ++ [FST])
bcc (RSnd t) = do
                c <- bcc t
                return (c ++ [SND])
bcc (RPair t u) = do
                    c1 <- bcc t
                    c2 <- bcc u
                    return (c1 ++ c2 ++ [PAIR])
bcc RUnit = return [UNIT]
bcc (RPrint str t) = do
                      c <- bcc t
                      return (c ++ [PRINT] ++ string2bc str ++ [NULL, PRINTN]) -- string2bc convierte el null?
bcc (RIfZ c t u) = do
                    condCode <- bcc c
                    c1 <- bcc t
                    c2 <- bcc u
                    let long1 = length c1
                    let long2 = length c2 
                    return (condCode ++ [IFZ] ++ [long1 + 2] ++ c1 ++ [JUMP] ++ [long2] ++ c2) -- aca sumamos 2 porque es la longitud de la primer rama, mas l2 y JUMP.
bcc (RFix t)     = do
                    c <- bcc (RLam t) -- genio !!!
                    return (c ++ [FIX])

bccSinOpt :: MonadFD4 m => RTm -> m Bytecode
bccSinOpt (RNat n) = return (CONST : [n])
bccSinOpt (RBinOp Add t u) = do 
                        c1 <- bccSinOpt t 
                        c2 <- bccSinOpt u 
                        return (c1 ++ c2 ++ [ADD])
bccSinOpt (RBinOp Sub t u) = do
                        c1 <- bccSinOpt t
                        c2 <- bccSinOpt u 
                        return (c1 ++ c2 ++ [SUB]) 
bccSinOpt (RV i) = return (ACCESS : [i])
bccSinOpt (RApp f e) = do 
                  cf <- bccSinOpt f
                  ca <- bccSinOpt e
                  return (cf ++ ca ++ [CALL])
bccSinOpt (RLam t)   = do
                  byteCode <- bccSinOpt t
                  return ([FUNCTION] ++ [length byteCode + 1] ++ byteCode ++ [RETURN])
bccSinOpt (RLet t u) = do
                  c1 <- bccSinOpt t
                  c2 <- bccSinOpt u
                  return (c1 ++ [SHIFT] ++ c2 ++ [DROP])  
bccSinOpt (RFst t) = do
                c <- bccSinOpt t
                return (c ++ [FST])
bccSinOpt (RSnd t) = do
                c <- bccSinOpt t
                return (c ++ [SND])
bccSinOpt (RPair t u) = do
                    c1 <- bccSinOpt t
                    c2 <- bccSinOpt u
                    return (c1 ++ c2 ++ [PAIR])
bccSinOpt RUnit = return [UNIT]
bccSinOpt (RPrint str t) = do
                      c <- bccSinOpt t
                      return (c ++ [PRINT] ++ string2bc str ++ [NULL, PRINTN]) -- string2bc convierte el null?
bccSinOpt (RIfZ c t u) = do
                    condCode <- bccSinOpt c
                    c1 <- bccSinOpt t
                    c2 <- bccSinOpt u
                    let long1 = length c1
                    let long2 = length c2 
                    return (condCode ++ [IFZ] ++ [long1 + 2] ++ c1 ++ [JUMP] ++ [long2] ++ c2) -- aca sumamos 2 porque es la longitud de la primer rama, mas l2 y JUMP.
bccSinOpt (RFix t)     = do
                    c <- bccSinOpt (RLam t)
                    return (c ++ [FIX])


btt :: MonadFD4 m => RTm -> m Bytecode

btt (RApp f a) = do
                  fc <- bcc f
                  ac <- bcc a
                  return (fc ++ ac ++ [TAILCALL])
btt (RLet t u) = do
                  tc <- bcc t
                  ut <- btt u
                  return (tc ++ [SHIFT] ++ ut)
btt (RIfZ c t u) = do
                    condCode <- bcc c
                    c1 <- btt t
                    c2 <- btt u
                    let l = length c1
                    return (condCode ++ [IFZ, l] ++ c1 ++ c2 )

btt t          = do
                  tc <- bcc t
                  return (tc ++ [RETURN])


-- ord/chr devuelven los codepoints unicode, o en otras palabras
-- la codificación UTF-32 del caracter.
string2bc :: String -> Bytecode
string2bc = map ord

bc2string :: Bytecode -> String
bc2string = map chr

bytecompileModule :: MonadFD4 m => Module -> m Bytecode
bytecompileModule m = do
  code <- bccSinOpt (lower m)
  pure (code ++ [STOP])
-- No evaluar las declaraciones antes de compilar: duplicaria sus efectos.

bytecompileModuleOptimizado :: MonadFD4 m => Module -> m Bytecode
bytecompileModuleOptimizado m = do
  code <- bcc (lower m)
  pure (code ++ [STOP])

-- | Toma un bytecode, lo codifica y lo escribe un archivo
bcWrite :: Bytecode -> FilePath -> IO ()
bcWrite bs filename
  | all fits bs = BS.writeFile filename (encode $ BC $ fromIntegral <$> bs)
  | otherwise = ioError (userError "Bytecode fuera del rango de 32 bits")
  where fits n = n >= 0 && toInteger n <= toInteger (maxBound :: Word32)

---------------------------
-- * Ejecución de bytecode
---------------------------

-- | Lee de un archivo y lo decodifica a bytecode
bcRead :: FilePath -> IO Bytecode
bcRead filename = do
  bytes <- BS.readFile filename
  if BS.null bytes || BS.length bytes `mod` 4 /= 0
    then ioError (userError "El archivo debe contener palabras de 32 bits completas")
    else let ws = un32 (decode bytes)
         in if any ((> toInteger (maxBound :: Int)) . toInteger) ws
              then ioError (userError "Esta VM requiere Int de al menos 64 bits")
              else pure (map fromIntegral ws)

runBC :: MonadFD4 m => Bytecode -> m ()
runBC bc = runBC' bc [] []

runBC' :: MonadFD4 m => Bytecode -> [Val] -> [Val] -> m ()
runBC' [] _ _ = return ()
runBC' (CONST:bs) env stack = case bs of
                                  (n : bs') -> runBC' bs' env (I n : stack)
                                  _ -> failFD4 "Se esperaba un entero para la constante. No debería llegar acá."
runBC' (ADD : bs) env stack = case stack of
                                  (I n1 : (I n2 : stack')) -> runBC' bs env (I (semBinaryOp ADD n2 n1) : stack')
                                  _ -> failFD4 "Se esperaban dos naturales."
runBC' (SUB : bs) env stack = case stack of
                                  (I n1 : (I n2 : stack')) -> runBC' bs env (I (semBinaryOp SUB n2 n1) : stack')
                                  _ -> failFD4 "Se esperaban dos naturales."
runBC' (ACCESS : bs) env stack = case bs of 
                                    (i : bs') -> runBC' bs' env ( (env !! i) : stack)
                                    _         -> failFD4 "Variable fuera de rango"
runBC' (CALL : bs) env stack = case stack of
                                  (v : (Fun ef cf : stack')) -> runBC' cf (v : ef) (RA env bs : stack')
                                  _ -> failFD4 "Error en ejecucion de CALL."
runBC' (FUNCTION : (len : bs)) env stack = runBC' (drop len bs) env (Fun env (take len bs) : stack)
runBC' (RETURN : _) _ stack = case stack of
                                  (v : (RA env code : stack')) -> runBC' code env (v:stack')
                                  _ -> failFD4 "Fallo al retornar la función."
runBC' (SHIFT : bs) env stack = case stack of
                                  (v : stack') -> runBC' bs (v:env) stack'
                                  _ -> failFD4 "Fallo: stack vacio al shiftear"
runBC' (DROP : bs) env stack = case env of
                                  (_ : env') -> runBC' bs env' stack
                                  _ -> failFD4 "RARO: ENTORNO VACIO."
runBC' (PAIR : bs) env stack = case stack of
                                  (v2 : (v1 : stack')) -> runBC' bs env (VPair v1 v2 : stack')
                                  _ -> failFD4 "Error al evaluar tupla."
runBC' (FST : bs) env stack = case stack of
                                (VPair v1 _ :stack') -> runBC' bs env (v1 : stack')
                                _ -> failFD4 "Se esperaba una tupla en FST."
runBC' (SND : bs) env stack = case stack of
                                (VPair _ v2 : stack') -> runBC' bs env (v2 : stack')
                                _ -> failFD4 "Se esperaba una tupla en SND."
runBC' (UNIT : bs) env stack = runBC' bs env (VUnit : stack)
runBC' (PRINTN : bs) env stack@(I n : _) = printFD4 (show n) >> runBC' bs env stack
runBC' (PRINT : bs) env stack = case break (== NULL) bs of
  (msg, _:rest) -> (liftIO . putStr) (bc2string msg) >> runBC' rest env stack
  _ -> failFD4 "Error en runtime en PRINT."
runBC' (FIX : bs) env stack = case stack of
                                (Fun ef cf : stack') -> let efix = ((Fun efix cf) : ef) in runBC' bs env (Fun efix cf : stack')
                                _ -> failFD4 "Error en FIX."
runBC' (IFZ : (len :bs)) env (I v:stack) = if v == 0 then runBC' bs env stack else runBC' (drop len bs) env stack
runBC' (JUMP : (len : bs)) env stack = runBC' (drop len bs) env stack
runBC' (STOP : _ ) _ _ = return ()

runBC' (TAILCALL : _) _ stack = case stack of
                                  (v : (Fun ef cf : stack')) -> runBC' cf (v : ef) stack'
                                  _ -> failFD4 "Error en runtime en TAILCALL."
runBC' _ _ _ = failFD4 "Error en runtime."

semBinaryOp :: Opcode -> Int -> Int -> Int
semBinaryOp ADD x y=  x + y
semBinaryOp SUB x y = max 0 (x - y)
semBinaryOp _ _ _ = 0