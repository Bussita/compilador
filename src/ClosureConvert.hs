-- | Completar según el apunte de conversión de clausuras.
module ClosureConvert (runCC) where

import Lang (Module)
import IR (IrDecls)

import Control.Monad.State
import Control.Monad.Writer


-- StateT es un transformador, que toma una monada y le agrega el estado
-- en nuestro caso el estado es el Int y la monada de abajo obvio el Write
-- el Writer escribe en la lista esa que se le pasa, usando tell
-- el contador se lee con get y se actualiza con put
-- evalStateT :: StateT s m a -> s -> m a
-- runWriter :: Writer w a -> (a, w) resultado y lo que se fue acumulando
-- en ambas, el a es Ir de la closureConvert

type CC = StateT Int (Writer [IrDecl])

fresh :: String -> CC Name
fresh prefijo = do
  n <- get              -- leo el contador
  put (n + 1)           -- lo incremento
  return ("$" ++ prefijo ++ show n)

-- type Module = [Decl TTerm] 
-- Decl { declPos, declName, declTy, declBody }

-- Va de termino a IR, me imagino que el Int del state debe ser que ??
-- Ver uso de la monada Writer y StateT

-- aca Ir es el resultado, o el tipo del valor que debe devolver, lo otro es la monada
-- podriamos poner CC Ir
closureConvert :: TTerm -> StateT Int (Writer [IrDecl]) Ir
closureConvert (V _ (Free x)) = return (V () (Free x))
closureConvert (V _ (Bound x)) = return (V () (Bound x))
closureConvert (V _ (Global x)) = return (V () (Global x))
closureConvert (Const _ c) = return (Const () c)
closureConvert (Lam _ name ty sc) = undefined
closureConvert (App _ f g) = return (App () f g)
closureConvert (Print _ s t) = do
                                  t' <- closureConvert t
                                  return (IrPrint s t')
closureConvert (BinaryOp _ op l r) = do
                                        l' <- closureConvert l
                                        r' <- closureConvert r
                                        return (IrBinaryOp op l' r')
closureConvert (Fix _ name ty sc2) = undefined
closureConvert (IfZ _ c t e) = do
                                c' <- closureConvert c
                                t' <- closureConvert t
                                e' <- closureConvert e
                                return (IrIfZ c' t' e' IrValue)
closureConvert (Let _ name ty sc) = undefined
closureConvert (UnaryOp _ op t) = do
                                t' <- closureConvert t
                                case op of
                                  Fst -> return (IrFst t')
                                  Snd -> return (IrSnd t')
closureConvert (Tuple _ l r) = do
                                l' <- closureConvert l
                                r' <- closureConvert r
                                return (IrTuple l' r')


runCC :: Module -> IrDecls
-- debe devolver un IrDecls que tiene un IrFun por cada fun o fix y un IrVal por cada declaracion global
-- osea lo que entiendo es que tenemos que ir recorriendo las declaraciones, supongo que ver su body
runCC modulo =

-- que toma runWriter? 
-- toma un writer con [IrDecl] (la lista de decls que se va escribiendo) y Ir (nuestro a)
-- pero deberia ser un [IrDecl] el a ??


