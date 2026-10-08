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
  (Bytecode, runBC, bcWrite, bcRead, bytecompileModule, showBC)
 where

import Lang
import Runtime (RTm, lower)
import MonadFD4

import qualified Data.ByteString.Lazy as BS
import Data.Binary ( Word32, Binary(put, get), decode, encode )
import Data.Binary.Put ( putWord32le )
import Data.Binary.Get ( getWord32le, isEmpty )

import Data.List (intercalate)
import Data.Char

type Opcode = Int
type Bytecode = [Int]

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
pattern NULL     = 0
pattern RETURN   = 1
pattern CONST    = 2
pattern ACCESS   = 3
pattern FUNCTION = 4
pattern CALL     = 5
pattern ADD      = 6
pattern SUB      = 7
pattern FIX      = 9
pattern STOP     = 10
pattern SHIFT    = 11
pattern DROP     = 12
pattern PRINT    = 13
pattern PRINTN   = 14
pattern JUMP     = 15
pattern IFZ      = 16
pattern PAIR     = 17
pattern FST      = 18
pattern SND      = 19
pattern UNIT     = 20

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
    name n = show n

showBC :: Bytecode -> String
showBC = intercalate "; " . showOps

-- Compilar el termino cerrado, sin consultar las declaraciones globales.
-- Incluir todos los constructores de RTm: nucleo, Unit y pares.
bcc :: MonadFD4 m => RTm -> m Bytecode
bcc _ = failFD4 "TP5: implementar la compilacion de RTm"

-- ord/chr devuelven los codepoints unicode, o en otras palabras
-- la codificación UTF-32 del caracter.
string2bc :: String -> Bytecode
string2bc = map ord

bc2string :: Bytecode -> String
bc2string = map chr

bytecompileModule :: MonadFD4 m => Module -> m Bytecode
bytecompileModule m = do
  code <- bcc (lower m)
  pure (code ++ [STOP])
-- No evaluar las declaraciones antes de compilar: duplicaria sus efectos.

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
runBC _ = failFD4 "TP5: implementar todas las instrucciones de la VM Haskell"
