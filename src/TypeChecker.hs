{-|
Module      : Typechecker
Description : Chequeo de tipos de términos y declaraciones.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

-}
module TypeChecker (
   tc,
   tcDecl 
   ) where

import Lang
import Global
import MonadFD4
import PPrint
import Subst
import Control.Monad ( when )
import qualified Data.Map.Strict as M

type TySubst = M.Map Name Ty -- Data.Map.Strict

applyTy :: TySubst -> Ty -> Ty
applyTy s (VarTy x) = case M.lookup x s of
                        Nothing -> VarTy x
                        Just t  -> t
applyTy s (FunTy t1 t2) = FunTy (applyTy s t1) (applyTy s t2)
applyTy s (TupleTy t1 t2) = TupleTy (applyTy s t1) (applyTy s t2)
applyTy _ t = t

-- se aplica s2 a los valores de s1 y se le suman las entradas de s2
-- s1 = { ?0 ↦ ?1 -> ?1 }
-- s2 = { ?1 ↦ Nat }
-- compose s2 s1 = { ?0 ↦ Nat -> Nat,  ?1 ↦ Nat }
compose :: TySubst -> TySubst -> TySubst
compose s1 s2 = M.map (applyTy s1) s2 `M.union` s1

applyScheme :: TySubst -> TyScheme -> TyScheme
applyScheme s (Forall xs t) = Forall xs (applyTy (foldr M.delete s xs) t)

-- env = [ x : ?0,  f : ?0 -> ?1 ]
-- s   = { ?0 ↦ Nat }
-- applyEnv s env  ==>  [ x : Nat,  f : Nat -> ?1 ]
applyEnv :: TySubst -> [(Name, TyScheme)] -> [(Name, TyScheme)]
applyEnv s env = [(x, applyScheme s sc) | (x, sc) <- env]

-- necesito el ftv para el generalize:
ftv :: Ty -> [Name]
ftv (VarTy x) = [x]
ftv (FunTy t1 t2) = ftv t1 ++ ftv t2
ftv (TupleTy t1 t2) = ftv t1 ++ ftv t2
ftv _ = []

ftvScheme :: TyScheme -> [Name]
ftvScheme (Forall xs t) = filter (`notElem` xs) (ftv t) --esto es magia

ftvEnv :: [(Name, TyScheme)] -> [Name]
ftvEnv env = concatMap (ftvScheme . snd) env

generalize :: [(Name, TyScheme)] -> Ty -> TyScheme
generalize env t = Forall vs t
  where
    envVars = ftvEnv env
    vs      = nub (filter (`notElem` envVars) (ftv t)) --nub [1, 2, 1, 3] devuelve [1, 2, 3]

instantiate :: MonadFD4 m => TyScheme -> m Ty
instantiate (Forall xs t) = do -- xs = [x, y, z], t = x -> y -> z
   freshVars <- mapM (const freshTy) xs -- freshVars = [?0, ?1, ?2]
   let s = M.fromList (zip xs freshVars) -- s = { x ↦ ?0, y ↦ ?1, z ↦ ?2 }
   return (applyTy s t) -- applyTy s t = t[x := ?0, y := ?1, z := ?2] = ?0 -> ?1 -> ?2

-- Osea pasamos de un Forall x,y, z . x -> y -> z a un tipo concreto ?0 -> ?1 -> ?2

data UnifyErr = Mismatch Ty Ty | Occurs Name Ty

-- mgu es el alg de robinson 
-- dada una restriccion tau = tau' devuelve una sustitucion s tal que s(tau) = s(tau'), la mas general
mgu :: Ty -> Ty -> Either UnifyErr TySubst
mgu UnitTy UnitTy = return M.empty
mgu NatTy NatTy = return M.empty
mgu (FunTy t1 t2) (FunTy t1' t2') = do
  s1 <- mgu t1 t1'
  s2 <- mgu (applyTy s1 t2) (applyTy s1 t2')
  return (compose s2 s1)
mgu (TupleTy t1 t2) (TupleTy t1' t2') = do
  s1 <- mgu t1 t1'
  s2 <- mgu (applyTy s1 t2) (applyTy s1 t2')
  return (compose s2 s1)
mgu (VarTy x) t = if t == VarTy x then return M.empty -- m empty es la identidad
                 else if x `elem` ftv t then Left (Occurs x t)
                 else return (M.singleton x t)
mgu t (VarTy x) = mgu (VarTy x) t
mgu t1 t2 = Left (Mismatch t1 t2)


unifyExpect :: MonadFD4 m => Pos -> Ty -> Ty -> m TySubst
unifyExpect p t1 t2 = case mgu t1 t2 of
  Left (Mismatch t1' t2') -> failPosFD4 p $ "No se puede unificar " ++ ppTy t1' ++ " con " ++ ppTy t2'
  Left (Occurs x t) -> failPosFD4 p $ "No se puede unificar " ++ ppTy (VarTy x) ++ " con " ++ ppTy t
  Right s -> return s

infer :: MonadFD4 m => [(Name, TyScheme)] -> Term -> m (TySubst, TTerm)
infer = undefined

zonkTm :: TySubst -> TTerm -> TTerm
zonkTm = undefined

-- | 'tc' chequea y devuelve el tipo de un término 
-- Si el término no está bien tipado, lanza un error
-- usando la interfaz de las mónadas @MonadFD4@.
tc :: MonadFD4 m => Term         -- ^ término a chequear
                 -> [(Name,Ty)]  -- ^ entorno de tipado
                 -> m TTerm        -- ^ tipo del término
tc (V p (Bound _)) _ = failPosFD4 p "typecheck: No deberia haber variables Bound"
tc (V p (Free n)) bs = case lookup n bs of
                           Nothing -> failPosFD4 p $ "Variable no declarada "++ppName n
                           Just ty -> return (V (p,ty) (Free n)) 
tc (V p (Global n)) bs = case lookup n bs of
                           Nothing -> failPosFD4 p $ "Variable no declarada "++ppName n
                           Just ty -> return (V (p,ty) (Global n))
tc (Const p (CNat n)) _ = return (Const (p,NatTy) (CNat n))
tc (Const p (CUnit)) _  = return (Const (p, UnitTy) CUnit)
tc (Print p str t) bs = do 
      tt <- tc t bs
      _ <- expect NatTy tt
      return (Print (p, NatTy) str tt)
tc (IfZ p c t t') bs = do
       ttc  <- tc c bs
       _ <- expect NatTy ttc
       tt  <- tc t bs
       tt' <- tc t' bs
       let ty = getTy tt
       _ <- expect ty tt'
       return (IfZ (p,ty) ttc tt tt')
tc (Lam p v ty t) bs = do
         tt <- tc (open v t) ((v,ty):bs)
         return (Lam (p, FunTy ty (getTy tt)) v ty (close v tt))
tc (App p t u) bs = do
         tt <- tc t bs
         (dom,cod) <- domCod tt
         tu <- tc u bs
         _ <- expect dom tu
         return (App (p,cod) tt tu)
tc (Fix p f fty x xty t) bs = do
         (dom, cod) <- domCod (V (p,fty) (Free f))
         when (dom /= xty) $ do
           failPosFD4 p "El tipo del argumento de un fixpoint debe coincidir con el \
                        \dominio del tipo de la función"
         let t' = open2 f x t
         tt' <- tc t' ((x,xty):(f,fty):bs)
         _ <- expect cod tt'
         return (Fix (p,fty) f fty x xty (close2 f x tt'))
tc (Let p v ty def t) bs = do
         tdef <- tc def bs
         _ <- expect ty tdef
         tt <- tc (open v t) ((v,ty):bs)
         return (Let (p,getTy tt) v ty tdef (close v tt))
tc (BinaryOp p op t u) bs = do
         tt <- tc t bs
         _ <- expect NatTy tt
         tu <- tc u bs
         _ <- expect NatTy tu
         return (BinaryOp (p,NatTy) op tt tu)
tc (UnaryOp p op t) bs = do
         tupleTyped <- tc t bs
         tipo <- return (getTy tupleTyped)
         case tipo of
            TupleTy ty1 ty2 -> case op of
                                 Fst -> return (UnaryOp (p,ty1) op tupleTyped)
                                 Snd -> return (UnaryOp (p,ty2) op tupleTyped)
            wrongType -> typeError tupleTyped ("Se esperaba TupleTy pero se dió " ++ show wrongType ++ "\n") 
tc (Tuple p t u) bs = do
         tt <- tc t bs
         ut <- tc u bs
         return (Tuple (p, TupleTy (getTy tt) (getTy ut)) tt ut)


-- | @'typeError' t s@ lanza un error de tipo para el término @t@ 
typeError :: MonadFD4 m => TTerm   -- ^ término que se está chequeando  
                        -> String -- ^ mensaje de error
                        -> m a
typeError t s = do 
   ppt <- pp t
   failPosFD4 (getPos t) $ "Error de tipo en "++ppt++"\n"++s
 
-- | 'expect' chequea que el tipo esperado sea igual al que se obtuvo
-- y lanza un error si no lo es.
expect :: MonadFD4 m => Ty    -- ^ tipo esperado
                     -> TTerm
                     -> m TTerm
expect ty tt = let ty' = getTy tt
               in if ty == ty' then return tt 
                               else typeError tt $ 
              "Tipo esperado: "++ ppTy ty
            ++"\npero se obtuvo: "++ ppTy ty'

-- | 'domCod chequea que un tipo sea función
-- | devuelve un par con el tipo del dominio y el codominio de la función
domCod :: MonadFD4 m => TTerm -> m (Ty, Ty)
domCod tt = case getTy tt of
    FunTy d c -> return (d, c)
    _         -> typeError tt $ "Se esperaba un tipo función, pero se obtuvo: " ++ ppTy (getTy tt)

-- | 'tcDecl' chequea el tipo de una declaración contra el tipo declarado
-- y la agrega al entorno de tipado de declaraciones globales
tcDecl :: MonadFD4 m  => Decl Term -> m (Decl TTerm)
tcDecl (Decl p n ty t) = do
    --chequear si el nombre ya está declarado
    mty <- lookupTy n
    case mty of
        Nothing -> do  --no está declarado
                  s <- get
                  tt <- tc t (tyEnv s)
                  _ <- expect ty tt
                  return (Decl p n ty tt)
        Just _  -> failPosFD4 p $ n ++" ya está declarado"
