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
   tcDecl,
   applyTy,
   zonkTm 
   ) where

import Data.List    ( nub )
import Common       ( Pos )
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
   freshVars <- mapM (const freshTyAux) xs -- freshVars = [?0, ?1, ?2]
   let s = M.fromList (zip xs freshVars) -- s = { x ↦ ?0, y ↦ ?1, z ↦ ?2 }
   return (applyTy s t) -- applyTy s t = t[x := ?0, y := ?1, z := ?2] = ?0 -> ?1 -> ?2

-- Osea pasamos de un Forall x,y, z . x -> y -> z a un tipo concreto ?0 -> ?1 -> ?2

data UnifyErr = Mismatch Ty Ty | Occurs Name Ty | ErrorRigida Name Ty

-- Devuelve true si una variable de tipo es flexible (es decir, que la asigno el elaborador).
-- Si devuelve false, es porque la variable fue anotada.
flexible :: Name -> Bool
flexible (c:_) = c == '?'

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
mgu tt@(VarTy x) t
                    | flexible x = if t == VarTy x then return M.empty -- m empty es la identidad
                                    else if x `elem` (ftv t) then Left (Occurs x t)
                                    else return (M.singleton x t)
                    | otherwise   = case t of
                                      VarTy y -> if x == y then return M.empty else if flexible y then return (M.singleton y tt)
                                                                                                  else Left (ErrorRigida x t)
                                      _       -> Left (ErrorRigida x t)
mgu t (VarTy x) = mgu (VarTy x) t
mgu t1 t2 = Left (Mismatch t1 t2)


unifyExpect :: MonadFD4 m => Pos -> Ty -> Ty -> m TySubst
unifyExpect p t1 t2 = case mgu t1 t2 of
  Left (Mismatch t1' t2') -> failPosFD4 p $ "No se puede unificar (type MISMATCH): " ++ ppTy t1' ++ " con " ++ ppTy t2'
  Left (Occurs x t) -> failPosFD4 p $ "No se puede unificar (OCCURS CHECK): " ++ ppTy (VarTy x) ++ " con " ++ ppTy t
  Left (ErrorRigida name t) -> failPosFD4 p $ "No se puede unificar (error de rígida): " ++ ppTy (VarTy name) ++ " con " ++ ppTy t
  Right s -> return s

-- (id, Forall alfa. alfa -> alfa).
infer :: MonadFD4 m => [(Name, TyScheme)] -> Term -> m (TySubst, TTerm)
infer _ (Const p c@(CNat n)) = return (M.empty, Const (p, NatTy) c)
infer _ (Const p c@(CUnit))  = return (M.empty, Const (p, UnitTy) c) 
infer _ t@(V p (Bound i)) = failPosFD4 p $ "Error al tratar de inferir el tipo de una variable ligada."
infer env (V p (Free name)) = do
                                  let mscheme = lookupAux env name
                                  case mscheme of
                                    Just scheme -> instantiate scheme >>= (\ty -> return (M.empty,(V (p, ty) (Free name))))
                                    Nothing     -> failPosFD4 p $ "Error variable libre sin esquema asociado."
                                  where
                                    lookupAux [] _ = Nothing
                                    lookupAux ((nm, sch):xs) name = if name == nm then Just sch else lookupAux xs name

infer env (V p (Global name)) = do
                                    let mscheme = lookupAux env name
                                    case mscheme of
                                      Just scheme -> instantiate scheme >>= (\ty -> return (M.empty,(V (p, ty) (Global name))))
                                      Nothing     -> failPosFD4 p $ "Error variable global sin esquema asociado."
                                    where
                                    lookupAux [] _ = Nothing
                                    lookupAux ((nm, sch):xs) name = if name == nm then Just sch else lookupAux xs name

infer env (Lam p name ty sc) = do
                                      (s,ttm) <- infer ([(name, monoTy ty)] ++ env) (open name sc)
                                      return (s, Lam (p, FunTy (applyTy s ty) (getTy ttm)) name (applyTy s ty) (close name ttm))

infer env (App p t1 t2) = do
                            (s1, ttm1) <- infer env t1
                            let env' = applyEnv s1 env
                            (s2, ttm2) <- infer env' t2
                            
                            fresh <- freshTyAux

                            let ty1 = applyTy s2 (getTy ttm1)
                            let ty2 = getTy ttm2
                            s3 <- unifyExpect p ty1 (FunTy ty2 fresh)
                            return (compose s3 (compose s2 s1), App (p, applyTy s3 fresh) ttm1 ttm2)

infer env (BinaryOp p op t1 t2) = do
                                  (s1, ttm1) <- infer env t1
                                  let env' = applyEnv s1 env
                                  (s2, ttm2) <- infer env' t2
                                  
                                  let ty1 = applyTy s2 (getTy ttm1)

                                  -- ponemos al dia el tipo 1 antes de unificar
                                  s3 <- unifyExpect p ty1 NatTy
                                  -- ponemos al dia el tipo 2 antes de unificar
                                  let ty2 = applyTy s3 (getTy ttm2)
                                  s4 <- unifyExpect p ty2 NatTy
                                  
                                  -- no hace falta actualizar el entorno de tipado justo antes de retornar? creo que no
                                  return (compose s4 (compose s3 (compose s2 s1)), BinaryOp (p, NatTy) op ttm1 ttm2)

infer env (IfZ p t1 t2 t3) = do
                              (s1, ttm1) <- infer env t1
                              let env2 = applyEnv s1 env
                              (s2, ttm2) <- infer env2 t2
                              let env3 = applyEnv s2 env2
                              (s3, ttm3) <- infer env3 t3

                              -- ponemos al dia el tipo 1 antes de unificar
                              let ty1 = applyTy (compose s3 s2) (getTy ttm1)
                              s4 <- unifyExpect p ty1 NatTy

                              let ty2 = applyTy (compose s4 s3) (getTy ttm2)
                              let ty3 = applyTy s4 (getTy ttm3)

                              s5 <- unifyExpect p ty2 ty3

                              return (compose s5 (compose s4 (compose s3 (compose s2 s1))), IfZ (p,ty2) ttm1 ttm2 ttm3)

infer env (Tuple p t1 t2) = do
                              (s1, ttm1) <- infer env t1
                              let env2 = applyEnv s1 env

                              (s2, ttm2) <- infer env2 t2

                              let ty1 = applyTy s2 (getTy ttm1)
                              let ty2 = getTy ttm2

                              return (compose s2 s1, Tuple (p, TupleTy ty1 ty2) ttm1 ttm2)

infer env (Let p name ty t1 sc) = do
                                    (s1,ttm1) <- infer env t1
                                    let env2 = applyEnv s1 env
                                    -- no entiendo bien por que deberiamos hacer esto segun el apunte.
                                    s2 <- unifyExpect p (getTy ttm1) ty

                                    let env3 = applyEnv s2 env2

                                    let nameScheme = generalize env2 (getTy ttm1)
                                    (s3, ttm2) <- infer ([(name, nameScheme)] ++ env3) (open name sc)
                                    return (compose s3 (compose s2 s1), Let (p, getTy ttm2) name ty ttm1 (close name ttm2))

infer env (Print p str t) = do
                              (s, ttm) <- infer env t
                              s2 <- unifyExpect p (getTy ttm) NatTy
                              return (compose s2 s, Print (p, NatTy) str ttm)

infer env (UnaryOp p op t) = do
                              (s, ttm) <- infer env t

                              fresh1 <- freshTyAux
                              fresh2 <- freshTyAux

                              s' <- unifyExpect p (getTy ttm) (TupleTy fresh1 fresh2)

                              case op of
                                Fst -> return (compose s' s, UnaryOp (p, applyTy s' fresh1) op ttm)
                                Snd -> return (compose s' s, UnaryOp (p, applyTy s' fresh2) op ttm) 

infer env (Fix p f fty x xty sc) = do
                                          (s1, ttm) <- infer ([(f, monoTy fty), (x,monoTy xty)] ++ env) (open2 f x sc)
                                          let env2 = applyEnv s1 env

                                          fresh <- freshTyAux

                                          s2 <- unifyExpect p fty (FunTy xty fresh)

                                          let fresh' = applyTy s2 fresh
                                          let ty = applyTy s2 (getTy ttm)
                                          
                                          s3 <- unifyExpect p ty fresh'
                                          return (compose s3 (compose s2 s1), Fix (p, FunTy xty ty) f fty x xty (close2 f x ttm))




zonkTm :: TySubst -> TTerm -> TTerm
zonkTm s (V (p, ty) x) = V (p, applyTy s ty) x
zonkTm s (Const (p, ty) x) = Const (p, applyTy s ty) x
zonkTm s (Lam (p, ty) x ty' (Sc1 y)) = Lam (p, applyTy s ty) x (applyTy s ty') (Sc1 $ zonkTm s y)
zonkTm s (App (p, ty) x y ) = App (p, applyTy s ty) (zonkTm s x) (zonkTm s y)
zonkTm s (Print (p, ty) msg y) = Print (p, applyTy s ty) msg (zonkTm s y)
zonkTm s (BinaryOp (p, ty) op y z ) = BinaryOp (p, applyTy s ty) op (zonkTm s y) (zonkTm s z)
zonkTm s (UnaryOp (p, ty) op t) = UnaryOp (p, applyTy s ty) op (zonkTm s t)
zonkTm s (Fix (p, ty) x xty y yty (Sc2 z)) = Fix (p, applyTy s ty) x (applyTy s xty) y (applyTy s yty) (Sc2 $ zonkTm s z)
zonkTm s (IfZ (p, ty) x y z) = IfZ (p, applyTy s ty) (zonkTm s x) (zonkTm s y) (zonkTm s z)
zonkTm s (Let (p, ty) x xty y (Sc1 z)) = Let (p, applyTy s ty) x (applyTy s xty) (zonkTm s y) (Sc1 $ zonkTm s z)
zonkTm s (Tuple (p, ty) t u) = Tuple (p, applyTy s ty) (zonkTm s t) (zonkTm s u) 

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
tcDecl (Decl p n (Forall xs ty) t) = do -- sabemos que del elab viene como monoTy, es decir, forall [] ty
    --chequear si el nombre ya está declarado
    mty <- lookupTy n
    case mty of
        Nothing -> do  --no está declarado
                  s <- get
                  (subst, inferedTm) <- infer (tyEnv s) t
                  substTotal <- unifyExpect p (applyTy subst ty) (getTy inferedTm)
                  let zonked = zonkTm (compose substTotal subst) inferedTm

                  let gen = generalize (applyEnv (compose substTotal subst) (tyEnv s)) (getTy zonked)
                      (prettyGen, renombres) = decorar gen

                  return (Decl p n prettyGen (zonkTm renombres zonked))
        Just _  -> failPosFD4 p $ n ++" ya está declarado"

convocados :: [String]
convocados = nub
  [ "Messi" ,"Martinez", "Musso", "Rulli", "Beltran"
  , "Giay", "Balerdi", "Romero", "Martinez", "Medina", "Tagliafico"
  , "Vega", "Gomez", "Palacios", "Otamendi"
  , "Fernandez", "Mac Allister", "Barco", "Lo Celso", "Palacios", "De Paul"
  , "Paz", "Mastantuono", "Soule", "Simeone", "Gonzalez", "Prestianni"
  , "Fernandez", "Simon", "Andrada", "Flores"
  , "Lopez", "Castro", "Alvarez", "Martinez", "Bussanich", "Gimenez"
  ]

decorar :: TyScheme -> (TyScheme, TySubst)
decorar (Forall xs t) = (Forall ys (applyTy renombre t), renombre)
  where
    ys  = zipWith const convocados xs
    renombre = M.fromList (zip xs (map VarTy ys))
