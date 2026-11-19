-- | Completar según el apunte de conversión de clausuras.
module ClosureConvert (runCC) where

import Lang
import IR 
import Subst
import           Data.List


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
  return (prefijo ++ "_" ++ show n)

irTy :: Ty -> IrTy
irTy NatTy     = IrInt
irTy UnitTy    = IrUnitTy
irTy (FunTy _ _) = IrClo
irTy (TupleTy _ _)   = IrPairTy
irTy (VarTy _)     = IrValue


capturas :: TTerm -> [(Name, IrTy)]
capturas ttm = nub (capturas' ttm)

capturas' (V (_,ty) (Free x)) = [(x, irTy ty)]
capturas' (V (_,ty) (Bound x)) = []
capturas' (V (_,ty) (Global x)) = []
capturas' (Const _ c) = []
capturas' (Lam _ name ty (Sc1 tt)) = capturas' tt
capturas' (App _ f arg) = capturas' f ++ capturas' arg
capturas' (Print _ _ t) = capturas' t
capturas' (BinaryOp _ _ l r) = capturas' l ++ capturas' r
capturas' (UnaryOp _ _ t) = capturas' t
capturas' (Fix _ _ _ _ _ (Sc2 t)) = capturas' t
capturas' (IfZ _ c t e) = capturas' c ++ capturas' t ++ capturas' e
capturas' (Let _ _ _ e (Sc1 t)) = capturas' e ++ capturas' t
capturas' (Tuple _ t u) = capturas' t ++ capturas' u

-- type Module = [Decl TTerm] 
-- Decl { declPos, declName, declTy, declBody }

-- Va de termino a IR, me imagino que el Int del state debe ser que ??
-- Ver uso de la monada Writer y StateT

-- aca Ir es el resultado, o el tipo del valor que debe devolver, lo otro es la monada
-- podriamos poner CC Ir
closureConvert :: TTerm -> StateT Int (Writer [IrDecl]) Ir
closureConvert (V _ (Free x)) = return (IrVar x)
closureConvert (V _ (Bound x)) = error "No debería llegar acá"
closureConvert (V _ (Global x)) = return (IrGlobal x)
closureConvert (Const _ c) = case c of
                                  CNat n -> return (IrConst c)
                                  CUnit  -> return (IrUnit)
closureConvert (Lam _ name ty sc@(Sc1 t)) = do
                                      nuevoName <- fresh "code"
                                      nombreClausura <- fresh "clo"
                                      nombreArg <- fresh "arg"
                                      nombreScope <- fresh "x"
                                      
                                      let opened = open nombreScope sc
                                      let tipoRetOpened = getTy opened
                                      let caps = capturas t

                                      t' <- closureConvert opened

                                      -- hacer cosas sobre t' para obtenerlo como Ir con las varibles libres (que estan ligadas afuera del scope) contempladas
                                      

                                      tell [(IrFun nuevoName IrValue [(nombreClausura, IrClo), (nombreArg, IrValue)] cuerpoFinal)]
                                      
                                      return (MkClosure nuevoName [] )
closureConvert (App (_,ty) f arg) = do
                                let (tf, targ) = (irTy (getTy f), irTy (getTy arg))
                                f' <- closureConvert f
                                arg' <- closureConvert arg
                                
                                let codigo = IrAccess f' IrFunTy 0
                                let args = IrAccess f' targ 1 
                                return (IrCall f' [codigo, args] (irTy ty))
closureConvert (Print _ s t) = do
                                  t' <- closureConvert t
                                  return (IrPrint s t')
closureConvert (BinaryOp _ op l r) = do
                                        l' <- closureConvert l
                                        r' <- closureConvert r
                                        return (IrBinaryOp op l' r')
closureConvert (Fix _ name1 ty1 name2 ty2 sc2) = return (IrVar "placeholderFix") 

closureConvert (IfZ _ c t e) = do
                                let tipo = irTy (getTy t) 
                                c' <- closureConvert c
                                t' <- closureConvert t
                                e' <- closureConvert e
                                return (IrIfZ c' t' e' tipo)
closureConvert (Let _ name ty term sc) = do
                                      nuevoName <- fresh "let"
                                      nameScope <- fresh "letScope"
                                      let opened = open nameScope sc

                                      term' <- closureConvert term
                                      sc' <- closureConvert opened

                                      return (IrLet nuevoName (irTy ty) term' sc' )
                                        
closureConvert (UnaryOp _ op t) = do
                                t' <- closureConvert t
                                case op of
                                  Fst -> return (IrFst (IrUnpack IrPairTy t'))
                                  Snd -> return (IrSnd (IrUnpack IrPairTy t'))
closureConvert (Tuple _ l r) = do
                                l' <- closureConvert l
                                r' <- closureConvert r
                                return (IrPair l' r')


runCC :: Module -> IrDecls
-- debe devolver un IrDecls que tiene un IrFun por cada fun o fix y un IrVal por cada declaracion global
-- osea lo que entiendo es que tenemos que ir recorriendo las declaraciones, supongo que ver su body
runCC ds = let (a,w) = runWriter (evalStateT (mapM (closureConvert . declBody) ds) 0)
           in IrDecls w


-- que toma runWriter? 
-- toma un writer con [IrDecl] (la lista de decls que se va escribiendo) y Ir (nuestro a)
-- pero deberia ser un [IrDecl] el a ??


