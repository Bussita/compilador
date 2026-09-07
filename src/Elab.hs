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

module Elab ( elab, elabDecl ) where

import Lang
import Subst
import MonadFD4 ( MonadFD4, failPosFD4 )

-- | Aplana los multibinders: @[([x,y],σ),([z],τ)]@ pasa a @[(x,σ),(y,σ),(z,τ)]@
expandBinders :: [([Name], STy)] -> [(Name, STy)]
expandBinders bs = [ (x, ty) | (xs, ty) <- bs, x <- xs ]

-- | Reconstruye un binder simple como multibinder
single :: (Name, STy) -> ([Name], STy)
single (x, ty) = ([x], ty)

-- | El tipo de una función a partir de sus binders y su tipo de retorno:
-- @buildFunTy [(x,σ),(y,τ)] ρ = σ -> τ -> ρ@
buildFunTy :: [(Name, STy)] -> STy -> STy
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
elab' env (SLam p bs t) = case expandBinders bs of
  [] -> failPosFD4 p "fun requiere al menos un argumento"
  bs' -> elabLam env bs'
  where
    elabLam env' []            = elab' env' t
    elabLam env' ((x,xty):rest) =
      Lam p x xty . close x <$> elabLam (x:env') rest

-- fix (f:τf) (x:τ) (x₁:τ₁) ... -> t: el fix abstrae solo el primer argumento,
-- el resto se desugara a un fun dentro del cuerpo
elab' env (SFix p (f,fty) bs t) = case expandBinders bs of
  [] -> failPosFD4 p "fix requiere al menos un argumento"
  (x,xty):rest ->
    let body = if null rest then t else SLam p (map single rest) t
    in  Fix p f fty x xty . close2 f x <$> elab' (x:f:env) body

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
elab' env (SLet p False (v,vty) [] def body) =
  Let p v vty <$> elab' env def <*> (close v <$> elab' (v:env) body)

-- let f (x₁:τ₁) ... : τ = def in body  ≡  let f : τ₁ -> ... -> τ = fun (x₁:τ₁) ... -> def in body
elab' env (SLet p False (f,rty) bs def body) =
  elab' env (SLet p False (f, buildFunTy (expandBinders bs) rty) [] (SLam p bs def) body)

-- let rec f (x:τ) : τ' = def in body  ≡  let f : τ -> τ' = fix (f : τ -> τ') (x:τ) -> def in body
-- Con más de un argumento se reescribe al caso de un argumento:
-- let rec f (x₁:τ₁) (x₂:τ₂) : τ = def  ≡  let rec f (x₁:τ₁) : τ₂ -> τ = fun (x₂:τ₂) -> def
elab' env (SLet p True (f,rty) bs def body) = case expandBinders bs of
  [] -> failPosFD4 p "let rec requiere al menos un argumento"
  [(x,xty)] ->
    let fty = FunTy xty rty
    in  elab' env (SLet p False (f,fty) [] (SFix p (f,fty) [([x],xty)] def) body)
  (x,xty):rest ->
    elab' env (SLet p True (f, buildFunTy rest rty) [single (x,xty)]
                    (SLam p (map single rest) def) body)

elabType :: MonadFD4 m => SDecl -> m Ty
elabType sd@(STypeDecl p name ty) = case elabType' name ty of
                                      Just ty' -> return ty'
                                      Nothing  -> failPosFD4 ("Fallo en la elaboración del tipo " ++ name ++ " hacia el tipo" ++ (show ty))   

elabType' :: MonadFD4 m => Name -> Ty -> m (Maybe Ty)
elabType' name t               = do
                                    t' <- lookupSyn name
                                    if t' == t then return (Just t') else return Nothing
-- | Elabora una declaración superficial, desugarando los argumentos y el
-- @rec@ igual que en los términos. El tipo completo de la declaración se
-- calcula a partir de los binders y el tipo de retorno declarado.
elabDecl :: MonadFD4 m => SDecl -> m (Decl Term)
elabDecl sd@(STypeDecl p name ty) = TypeDecl p name <$> elabType sd
elabDecl sd@(SDecl p False v []  ty body) = Decl p v (elabType ty) <$> elab body
elabDecl sd@(SDecl p False f bs rty body) =
  Decl p f (buildFunTy (expandBinders bs) (elabType rty) ) <$> elab (SLam p bs body)
elabDecl sd@(SDecl p True  f bs rty body) = case expandBinders bs of
  [] -> failPosFD4 p "let rec requiere al menos un argumento"
  [(x,xty)] ->
    let fty = FunTy xty rty
    in  Decl p f (elabType fty) <$> elab (SFix p (f,fty) [([x],xty)] body)
  (x,xty):rest ->
    elabDecl (SDecl p True f [single (x,xty)] (buildFunTy rest rty)
                    (SLam p (map single rest) body))
