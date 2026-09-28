{-|
Module      : Elab
Description : Elabora un término fully named a uno locally closed.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

Este módulo permite elaborar términos y declaraciones para convertirlas desde
fully named (@STerm@) a locally closed (@Term@). La elaboración también elimina
el azúcar sintáctico: multibinders, funciones de varios argumentos, @let@ con
argumentos, @let rec@, y @print@ sin aplicar (ver el apunte de azúcar sintáctico).

La elaboración puede fallar (por ejemplo, un @let rec@ sin argumentos no puede
desugararse a un @fix@), por eso trabaja en la mónada 'MonadFD4'.
-}

module Elab ( elab, elabDecl, elabTy ) where

import Lang
import Subst
import Common ( Pos )
import MonadFD4 ( MonadFD4, failPosFD4, lookupSyn, freshTy )

-- | Aplana los multibinders: @[([x,y],σ),([z],τ)]@ pasa a @[(x,σ),(y,σ),(z,τ)]@
expandBinders :: MonadFD4 m => [([Name], Maybe STy)] -> m [(Name, STy)]
expandBinders bs = do
  grupos <- mapM expand bs -- grupos :: [[ (Name, STy) ]] 
  return (concat grupos)
  where 
    expand (xs, mty) = mapM par xs -- expand me da una lista de pares (x, ty) para cada x en xs, usando el tipo mty o generando uno fresco
      where par x = do ty <- orFresh mty
                       return (x, ty)

-- Ejemplo: 
--  expandBinders [ (["x","y"], Just NatTy), (["z"], Nothing) ]
--  = [ ("x",NatTy), ("y",NatTy), ("z", SVarTy ?0) ]

-- | Reconstruye un binder simple como multibinder
single :: (Name, STy) -> ([Name], Maybe STy)
single (x, ty) = ([x], Just ty)

-- | El tipo de una función a partir de sus binders y su tipo de retorno:
-- @buildFunTy [(x,σ),(y,τ)] ρ = σ -> τ -> ρ@
buildFunTy :: [(Name,  STy)] -> STy -> STy
buildFunTy bs rty = foldr (SFunTy . snd) rty bs

-- | 'elab' desugara y transforma variables ligadas en índices de de Bruijn
-- en un término dado.
elab :: MonadFD4 m => STerm -> m Term
elab = elab' []

elab' :: MonadFD4 m => [Name] -> STerm -> m Term
elab' env (SV p v) =
  -- Tenemos que ver si la variable es Global o es un nombre local
  -- En env llevamos la lista de nombres locales.
  if v `elem` env
    then return (V p (Free v))
    else return (V p (Global v))

elab' _ (SConst p c) = return (Const p c)

-- fun (x₁:τ₁) ... (xₙ:τₙ) -> t  se elabora a lambdas anidadas
elab' env (SLam p bs t) = do -- Lo tengo quer cambiar pq expandbinders no es mas una lista es monadico
  bs' <- expandBinders bs
  case bs' of
    [] -> failPosFD4 p "fun requiere al menos un argumento"
    _ -> elabLam env bs'
  where -- Lo dejo como estaba:
    elabLam env' [] = elab' env' t
    elabLam env' ((x,xty):rest) = do
      xty' <- elabTy p xty
      Lam p x xty' . close x <$> elabLam (x:env') rest

-- fix (f:τf) (x:τ) (x₁:τ₁) ... -> t: el fix abstrae solo el primer argumento,
-- el resto se desugara a un fun dentro del cuerpo
elab' env (SFix p (f,fty) bs t) = do -- lo mismo, expandBinders es monadico
  bs' <- expandBinders bs
  case bs' of
    [] -> failPosFD4 p "fix requiere al menos un argumento"
    (x,xty):rest -> do --queda igual menos el orFresh 
      fty' <- elabTy p =<< orFresh fty
      xty' <- elabTy p xty
      let body = if null rest then t else SLam p (map single rest) t
      Fix p f fty' x xty' . close2 f x <$> elab' (x:f:env) body


elab' env (SIfZ p c t e) = IfZ p <$> elab' env c <*> elab' env t <*> elab' env e

-- tuplas
elab' env (STuple i t u) = Tuple i <$> elab' env t <*> elab' env u 

-- Operadores unarios (por ahora solo Fst y Snd)
elab' env (SUnaryOp i o t) = UnaryOp i o <$> elab' env t
-- Operadores binarios
elab' env (SBinaryOp i o t u) = BinaryOp i o <$> elab' env t <*> elab' env u
-- Operador Print aplicado
elab' env (SPrint i str (Just t)) = Print i str <$> elab' env t
-- print "msg" sin aplicar: η-expansión a  fun (x:Nat) -> print "msg" x
elab' _ (SPrint i str Nothing) =
  return $ Lam i "x" NatTy (close "x" (Print i str (V i (Free "x"))))
-- Aplicaciones generales
elab' env (SApp p h a) = App p <$> elab' env h <*> elab' env a


-- let (x:τ) = def in body  (forma núcleo)
elab' env (SLet p False (v,vty) [] def body) = do
  vty' <- elabTy p =<< orFresh vty
  Let p v vty' <$> elab' env def <*> (close v <$> elab' (v:env) body)

-- let f (x₁:τ₁) ... : τ = def in body  ≡  let f : τ₁ -> ... -> τ = fun (x₁:τ₁) ... -> def in body
elab' env (SLet p False (f,rty) bs def body) = do
  bs' <- expandBinders bs
  rty' <- orFresh rty
  elab' env (SLet p False (f, Just (buildFunTy bs' rty')) [] (SLam p (map single bs') def) body)

-- let rec f (x:τ) : τ' = def in body  ≡  let f : τ -> τ' = fix (f : τ -> τ') (x:τ) -> def in body
-- Con más de un argumento se reescribe al caso de un argumento:
-- let rec f (x₁:τ₁) (x₂:τ₂) : τ = def  ≡  let rec f (x₁:τ₁) : τ₂ -> τ = fun (x₂:τ₂) -> def
elab' env (SLet p True (f,rty) bs def body) = do
  bs' <- expandBinders bs
  rty' <- orFresh rty
  case bs' of
    [] -> failPosFD4 p "let rec requiere al menos un argumento"
    [(x,xty)] ->
      let fty = SFunTy xty rty'
      in  elab' env (SLet p False (f,Just fty) [] (SFix p (f,Just fty) [single (x,xty)] def) body)
    (x,xty):rest ->
      elab' env (SLet p True (f, Just (buildFunTy rest rty')) [single (x,xty)]
                      (SLam p (map single rest) def) body)

orFresh :: MonadFD4 m => Maybe STy -> m STy
orFresh Nothing   = freshTy
orFresh (Just ty) = return ty

-- va de un tipo superficial a un core, expandiendo los sinonimos
elabTy :: MonadFD4 m => Pos -> STy -> m Ty
elabTy _ SNatTy           = return NatTy
elabTy _ SUnitTy          = return UnitTy
elabTy p (SFunTy t u)     = FunTy   <$> elabTy p t <*> elabTy p u
elabTy p (STupleTy t u)   = TupleTy <$> elabTy p t <*> elabTy p u
elabTy p (SVarTy n)        = return (VarTy n)
elabTy p (CustomType n)   = do
  mty <- lookupSyn n
  case mty of
    Just ty -> return ty
    Nothing -> failPosFD4 p ("Tipo no declarado: " ++ n)
-- | Elabora una declaración superficial, desugarando los argumentos y el
-- @rec@ igual que en los términos. El tipo completo de la declaración se
-- calcula a partir de los binders y el tipo de retorno declarado.
elabDecl :: MonadFD4 m => SDecl -> m (Decl Term)
elabDecl (SDecl p False v []  ty body) = Decl p v <$> (monoTy <$> (elabTy p =<< orFresh ty)) <*> elab body
elabDecl (SDecl p False f bs rty body) = do
  bs' <- expandBinders bs
  rty' <- orFresh rty
  Decl p f <$> (monoTy <$> elabTy p (buildFunTy bs' rty')) <*> elab (SLam p (map single bs') body)
elabDecl (SDecl p True  f bs rty body) =
  do
  bs' <- expandBinders bs
  rty' <- orFresh rty
  case bs' of
    [] -> failPosFD4 p "let rec requiere al menos un argumento"
    [(x,xty)] ->
      let fty = SFunTy xty rty'
      in  Decl p f <$> (monoTy <$> elabTy p fty) <*> elab (SFix p (f, Just fty) [single (x,xty)] body) -- Just fty porque el tipo de retorno de f es fty
    (x,xty):rest ->
      elabDecl (SDecl p True f [single (x,xty)] (Just (buildFunTy rest rty'))
                      (SLam p (map single rest) body))
elabDecl (STypeDecl p _ _) = failPosFD4 p "elabDecl: una declaración de tipo no deberia llegar aca"