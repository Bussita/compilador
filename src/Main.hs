{-# LANGUAGE RecordWildCards #-}

{-|
Module      : Main
Description : Compilador de FD4.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental
-}

module Main where

import Control.Monad.Trans
import Data.Char ( isSpace )
import Control.Exception ( catch , IOException )
import System.IO ( hPrint, stderr, hPutStrLn )

import System.Exit ( exitWith, ExitCode(ExitFailure) )
import Options.Applicative

import Global
import Errors
import Lang
import Parse ( P, program, runP )
import Elab ( elabDecl, elabTy )
import Eval ( eval )
import PPrint ( ppDecl )
import MonadFD4
import TypeChecker ( tcDecl )
import Runtime
import CEK
import ClosureConvert
import IR
import C

import Bytecompile

-- | Parser de banderas
parseMode :: Parser (Mode,Bool)
parseMode = (,) <$>
      (flag' Typecheck ( long "typecheck" <> short 't' <> help "Chequear tipos e imprimir el término")
      <|> flag Eval Eval (long "eval" <> short 'e' <> help "Evaluar programa con máquina abstracta SOS.")
      <|> flag' EvalCEK (long "cek" <> short 'c' <> help "Evaluar programa con máquina abstracta CEK.")
      <|> flag' StatsCEK (long "stats" <> short 's' <> help "Estadísticas de máquina abstracta CEK.")
      <|> flag' ByteCompile (long "bytecompile" <> short 'm' <> help "Compilar a la Macchina.")
      <|> flag' RunVM (long "runVM" <> short 'r' <> help "Ejecutar bytecode en la Macchina.")
      <|> flag' ByteCompileOptimizado (long "bytecompileopt" <> short 'o' <> help "Ejecutar bytecode en la Macchina optimizada (opcional).")
      <|> flag' ClosureConvert (long "cc" <> short 'l' <> help "Convertir clausuras.")
      )
   <*> pure False

-- | Parser de opciones general, consiste de un modo y una lista de archivos a procesar
parseArgs :: Parser (Mode,Bool, [FilePath])
parseArgs = (\(a,b) c -> (a,b,c)) <$> parseMode <*> many (argument str (metavar "FILES..."))

main :: IO ()
main = execParser opts >>= go
  where
    opts = info (parseArgs <**> helper)
      ( fullDesc
     <> progDesc "Compilador de FD4"
     <> header "Compilador de FD4 de la materia Compiladores 2026" )

    go :: (Mode,Bool,[FilePath]) -> IO ()
    go (m,opt, files) =
              runOrFail (Conf opt m) $ mapM_ compileFile files

runOrFail :: Conf -> FD4 a -> IO a
runOrFail c m = do
  r <- runFD4 m c
  case r of
    Left err -> do
      liftIO $ hPrint stderr err
      exitWith (ExitFailure 1)
    Right v -> return v


loadFile ::  MonadFD4 m => FilePath -> m [SDecl]
loadFile f = do
    let filename = reverse(dropWhile isSpace (reverse f))
    x <- liftIO $ catch (readFile filename)
               (\e -> do let err = show (e :: IOException)
                         hPutStrLn stderr ("No se pudo abrir el archivo " ++ filename ++ ": " ++ err)
                         return "")
    parseIO filename program x

compileFile ::  MonadFD4 m => FilePath -> m ()
compileFile f = do
    m <- getMode
    case m of
      EvalCEK -> do
                  decls <- loadFile f
                  processed <- buildModule decls
                  let bigLet = lower processed
                  _ <- seek bigLet [] [] 0
                  return ()
      StatsCEK -> do -- evaluamos pero luego mostramos las estadísticas.
                  decls <- loadFile f
                  processed <- buildModule decls
                  let bigLet = lower processed
                  _ <- seek bigLet [] [] 0
                  t <- getTransitions
                  d <- getDepth
                  printErrFD4 ("Cantidad de transiciones: " ++ show t ++ " / Profundidad máxima: " ++ show d)
                  return ()
      ByteCompile -> do
                      decls <- loadFile f
                      processed <- buildModule decls
                      bc <- bytecompileModule processed
                      liftIO (bcWrite bc (sacarExtension f ++ ".bc"))
                      return ()
      ByteCompileOptimizado -> do
                      decls <- loadFile f
                      processed <- buildModule decls
                      bc <- bytecompileModuleOptimizado processed
                      liftIO (bcWrite bc (sacarExtension f ++ ".opt.bc"))
                      return ()
      ClosureConvert -> do
                  decls <- loadFile f
                  processed <- buildModule decls
                  let irdeclscc = runCC processed
                  liftIO $ writeFile (sacarExtension f ++ ".ir") (unlines (map show (irDecls irdeclscc)))
                  liftIO $ writeFile (sacarExtension f ++ ".c") (ir2C irdeclscc)
                  return ()
                  
      RunVM -> do
                  bc <- liftIO (bcRead f)
                  runBC bc
      _       -> do
                  decls <- loadFile f
                  mapM_ handleDecl decls

-- saca la extension fd4
sacarExtension :: FilePath -> FilePath
sacarExtension f = reverse (drop 4 (reverse f))

buildModule :: MonadFD4 m => [SDecl] -> m [Decl TTerm] 
buildModule [] = return []
buildModule (d:ds) = case d of
                        STypeDecl _ _ _ -> do 
                                            handleDecl d
                                            buildModule ds
                        _               -> do
                                            td <- typecheckDecl d
                                            addLetDecl td
                                            rest <- buildModule ds
                                            return (td : rest)

parseIO ::  MonadFD4 m => String -> P a -> String -> m a
parseIO filename p x = case runP p x filename of
                  Left e  -> throwError (ParseErr e)
                  Right r -> return r

evalDecl :: MonadFD4 m => Decl TTerm -> m (Decl TTerm)
evalDecl (Decl p x ty e) = do
    e' <- eval e
    return (Decl p x ty e')

handleDecl ::  MonadFD4 m => SDecl -> m ()
handleDecl (STypeDecl p name ty)
  | name == "Nat" || name == "Unit" =
    failPosFD4 p ("No se puede redefinir el tipo " ++ name)
  | otherwise = do
      msyn <- lookupSyn name
      case msyn of
        Just _  -> failPosFD4 p ("El sinónimo de tipo " ++ name ++ " ya está declarado")
        Nothing -> do
          ty' <- elabTy p ty
          addSyn name ty'
          
handleDecl d = do
        m <- getMode
        case m of
          Typecheck -> do
              td <- typecheckDecl d
              addLetDecl td
              ppterm <- ppDecl td
              printFD4 ppterm
          Eval -> do
              td <- typecheckDecl d
              ed <- evalDecl td
              addLetDecl ed
          _ -> failFD4 "Solo se puede hacer handleDecl con las banderas Typecheck/Eval."

typecheckDecl :: MonadFD4 m => SDecl -> m (Decl TTerm)
typecheckDecl sd = elabDecl sd >>= tcDecl
