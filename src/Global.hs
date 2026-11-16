{-|
Module      : Global
Description : Define el estado global del compilador
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

-}
module Global where

import Lang

data GlEnv = GlEnv {glb     :: [Decl TTerm], 
                    lastTyId :: Int,
                    nameMap :: [(Name, Ty)]} -- nameMap guarda tipos ya expandidos

-- ^ Entorno de tipado de declaraciones globales
tyEnv :: GlEnv ->  [(Name,TyScheme)]
tyEnv g = map (\d -> (declName d, declTy d)) (glb g)

{-
 Tipo para representar las banderas disponibles en línea de comando.
-}
data Mode =
    Typecheck
  | Eval
  | EvalCEK
  | ByteCompile
  | RunVM
  | ByteCompileOptimizado
data Conf = Conf {
    opt :: Bool,          --  ^ True, si estan habilitadas las optimizaciones.
    modo :: Mode
}

-- | Valor del estado inicial
initialEnv :: GlEnv
initialEnv = GlEnv  [] 0 []
