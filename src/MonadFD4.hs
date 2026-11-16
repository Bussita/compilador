{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# OPTIONS_GHC -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use <$>" #-}

{-|
Module      : MonadFD4
Description : Mónada con soporte para estado, errores, e IO.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

Definimos la clase de mónadas 'MonadFD4' que abstrae las mónadas con soporte para estado, errores e IO,
y la mónada 'FD4' que provee una instancia de esta clase.
-}

module MonadFD4 (
  FD4,
  runFD4,
  lookupDecl,
  lookupTy,
  lookupSyn,
  printFD4,
  printErrFD4,
  getMode,
  getOpt,
  failPosFD4,
  failFD4,
  addLetDecl,
  addSyn,
  catchErrors,
  freshTy,
  freshTyAux,
  decrementFreshTypes,
  countTransition,
  newMaxDepth,
  getTransitions,
  getDepth,
  MonadFD4,
  module Control.Monad.Except,
  module Control.Monad.State)
 where

import Common
import Lang
import Global
import Errors ( Error(..) )
import Control.Monad.State
import Control.Monad.Except
import Control.Monad.Reader
import System.IO

-- * La clase 'MonadFD4'

{-| La clase de mónadas 'MonadFD4' clasifica a las mónadas con soporte para una configuración Global 'Global.Conf', 
    para operaciones @IO@, estado de tipo 'Global.GlEnv', y errores de tipo 'Errors.Error'.

Las mónadas @m@ de esta clase cuentan con las operaciones:
   - @ask :: m Conf@
   - @get :: m GlEnv@
   - @put :: GlEnv -> m ()@
   - @throwError :: Error -> m a@
   - @catchError :: m a -> (Error -> m a) -> m a@
   - @liftIO :: IO a -> m a@

y otras operaciones derivadas de ellas, como por ejemplo
   - @modify :: (GlEnv -> GlEnv) -> m ()@
   - @gets :: (GlEnv -> a) -> m a@  
-}
class (MonadIO m, MonadState GlEnv m, MonadError Error m, MonadReader Conf m) => MonadFD4 m where

getOpt :: MonadFD4 m => m Bool
getOpt = asks opt

getMode :: MonadFD4 m => m Mode
getMode = asks modo

printFD4 :: MonadFD4 m => String -> m ()
printFD4 = liftIO . putStrLn

printErrFD4 :: MonadFD4 m => String -> m ()
printErrFD4 = liftIO . hPutStrLn stderr

addLetDecl :: MonadFD4 m => Decl TTerm -> m ()
addLetDecl d = modify (\s -> s { glb = d : glb s })

-- Incrementa un contador de tipos y devuelve un tipo nuevo
freshTy :: MonadFD4 m => m STy
freshTy = do
  s <- get
  let newId = lastTyId s + 1
  put s { lastTyId = newId }
  return (SVarTy ("?" ++ show newId))

-- Para pedir una variable fresca durante la inferencia de tipos.
freshTyAux :: MonadFD4 m => m Ty
freshTyAux = do
  s <- get
  let newId = lastTyId s + 1
  put s { lastTyId = newId }
  return (VarTy ("?" ++ show newId))

decrementFreshTypes :: MonadFD4 m => m ()
decrementFreshTypes = do
   s <- get
   let newId = lastTyId s - 1
   put s { lastTyId = newId }
   return ()

lookupDecl :: MonadFD4 m => Name -> m (Maybe TTerm)
lookupDecl nm = do
     s <- get
     case filter (hasName nm) (glb s) of
       (Decl { declBody=e }):_ -> return (Just e)
       [] -> return Nothing
   where hasName :: Name -> Decl a -> Bool
         hasName nm (Decl { declName = nm' }) = nm == nm'

lookupTy :: MonadFD4 m => Name -> m (Maybe TyScheme)
lookupTy nm = do
      s <- get
      return $ lookup nm (tyEnv s)

failPosFD4 :: MonadFD4 m => Pos -> String -> m a
failPosFD4 p s = throwError (ErrPos p s)

failFD4 :: MonadFD4 m => String -> m a
failFD4 = failPosFD4 NoPos

catchErrors  :: MonadFD4 m => m a -> m (Maybe a)
catchErrors c = catchError (Just <$> c)
                           (\e -> liftIO $ hPrint stderr e
                              >> return Nothing)

-- Actualización para sinónimo de tipos.
addSyn :: MonadFD4 m => Name -> Ty -> m ()
addSyn name ty = modify (\s -> s { nameMap = (name, ty) : nameMap s })

lookupSyn :: MonadFD4 m => Name -> m (Maybe Ty)
lookupSyn name = gets (lookup name . nameMap)

-- Helpers para las estadísticas.
countTransition :: MonadFD4 m => m ()
countTransition = modify (\s -> s {transitions = (transitions s) + 1})

newMaxDepth :: MonadFD4 m => Int -> m ()
newMaxDepth d = modify (\s -> if d >= (maxDepth s) then s { maxDepth = d } else s)

getTransitions :: MonadFD4 m => m Int
getTransitions = do
                  s <- get
                  return (transitions s)
getDepth :: MonadFD4 m => m Int
getDepth = do
            s <- get
            return (maxDepth s)
----
-- Importante, no eta-expandir porque GHC no hace una
-- eta-contracción de sinónimos de tipos
-- y Main no va a compilar al escribir `InputT FD4 ()`

-- | El tipo @FD4@ es un sinónimo de tipo para una mónada construida usando dos transformadores de mónada sobre la mónada @IO@.
-- El transformador de mónad @ExcepT Error@ agrega a la mónada IO la posibilidad de manejar errores de tipo 'Errors.Error'.
-- El transformador de mónadas @StateT GlEnv@ agrega la mónada @ExcepT Error IO@ la posibilidad de manejar un estado de tipo 'Global.GlEnv'.
type FD4 = ReaderT Conf (StateT GlEnv (ExceptT Error IO))

-- | Esta es una instancia vacía, ya que 'MonadFD4' no tiene funciones miembro.
instance MonadFD4 FD4

-- 'runFD4\'' corre una computación de la mónad 'FD4' en el estado inicial 'Global.initialEnv' 
runFD4' :: FD4 a -> Conf -> IO (Either Error (a, GlEnv))
runFD4' c conf =  runExceptT $ runStateT (runReaderT c conf)  initialEnv

runFD4:: FD4 a -> Conf -> IO (Either Error a)
runFD4 c conf = fmap fst <$> runFD4' c conf
