{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use record patterns" #-}
{-|
Module      : PPrint
Description : Pretty printer para FD4.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

-}

module PPrint (
    pp,
    ppTy,
    ppName,
    ppDecl
    ) where

import Lang
import Subst ( open, open2 )
import Common ( Pos )

import Data.Text ( unpack )
import Prettyprinter.Render.Terminal
  ( renderStrict, italicized, color, colorDull, Color (..), AnsiStyle )
import Prettyprinter
    ( (<+>),
      align,
      annotate,
      defaultLayoutOptions,
      layoutPretty,
      nest,
      sep,
      parens,
      Doc,
      Pretty(pretty) )
import MonadFD4 ( gets, MonadFD4 )
import Global ( GlEnv(glb) )

type STermTy = STm Pos Ty Name

freshen :: [Name] -> Name -> Name
freshen ns n = let cands = n : map (\i -> n ++ show i) [(0 :: Int)..] 
               in case filter (`notElem` ns) cands of
                  (fresh : _) -> fresh
                  []          -> error "freshen: raro... todos los nombres están usados."

-- | 'openAll' convierte términos locally nameless
-- a términos fully named abriendo todos las variables de ligadura que va encontrando
-- Debe tener cuidado de no abrir términos con nombres que ya fueron abiertos.
-- Estos nombres se encuentran en la lista ns (primer argumento).
openAll :: (i -> Pos) -> [Name] -> Tm i Var -> STermTy
openAll gp _ns (V p v) = case v of
      Bound i ->  SV (gp p) $ "(Bound "++show i++")" --este caso no debería aparecer
                                               --si el término es localmente cerrado
      Free x -> SV (gp p) x
      Global x -> SV (gp p) x
openAll gp _ns (Const p c) = SConst (gp p) c
openAll gp ns (Lam p x ty t) =
  let x' = freshen ns x
  in case openAll gp (x':ns) (open x' t) of
       -- resugaring: fusionamos lambdas anidadas en una lista de binders
       SLam _ bs t' -> SLam (gp p) (mergeBinders ([x'],ty) bs) t'
       t'           -> SLam (gp p) [([x'],ty)] t'
openAll gp ns (App p t u) = SApp (gp p) (openAll gp ns t) (openAll gp ns u)
openAll gp ns (Fix p f fty x xty t) =
  let
    x' = freshen ns x
    f' = freshen (x':ns) f
  in case openAll gp (x':f':ns) (open2 f' x' t) of
       -- resugaring: fix (f:τ) (x:σ) -> fun (y:ρ) -> t  se muestra  fix (f:τ) (x:σ) (y:ρ) -> t
       SLam _ bs t' -> SFix (gp p) (f',fty) (mergeBinders ([x'],xty) bs) t'
       t'           -> SFix (gp p) (f',fty) [([x'],xty)] t'
openAll gp ns (IfZ p c t e) = SIfZ (gp p) (openAll gp ns c) (openAll gp ns t) (openAll gp ns e)
openAll gp ns (Print p str t) = SPrint (gp p) str (Just (openAll gp ns t))
openAll gp ns (UnaryOp p op t) = SUnaryOp (gp p) op (openAll gp ns t)
openAll gp ns (BinaryOp p op t u) = SBinaryOp (gp p) op (openAll gp ns t) (openAll gp ns u)
openAll gp ns (Let p v ty m n) =
    let v'= freshen ns v
        body = openAll gp (v':ns) (open v' n)
    in  case resugarDef gp (v':ns) v' ty m of
          Just (isRec, bs, rty, def) -> SLet (gp p) isRec (v',rty) bs def body
          Nothing -> SLet (gp p) False (v',ty) [] (openAll gp ns m) body
openAll gp ns (Tuple p t u) = STuple (gp p) (openAll gp ns t) (openAll gp ns u)
-- | Agrega un binder al frente de una lista de binders, fusionándolo con el
-- primer grupo si comparten el tipo: @(x:Nat) (y z:Nat)@ pasa a @(x y z:Nat)@.
mergeBinders :: ([Name],Ty) -> [([Name],Ty)] -> [([Name],Ty)]
mergeBinders (xs,ty) ((ys,ty'):bs) | ty == ty' = (xs++ys,ty) : bs
mergeBinders b bs = b : bs

-- | Reconoce en la definición de un let (o de una declaración top-level) la
-- forma que deja la elaboración del azúcar de funciones, y reconstruye la
-- cabeza azucarada:
--
-- @let v : σ -> τ = fun (x:σ) -> t@    se muestra   @let v (x:σ) : τ = t@
-- @let v : τ = fix (f:τ) (x:σ) -> t@   se muestra   @let rec v (x:σ) : ρ = t@
--
-- Devuelve (¿es rec?, binders, tipo de retorno, definición ya abierta).
-- El binder del fix se abre con el nombre del propio let, para que las
-- llamadas recursivas se muestren con ese nombre.
resugarDef :: (i -> Pos) -> [Name] -> Name -> Ty -> Tm i Var
           -> Maybe (Bool, [([Name],Ty)], Ty, STermTy)
resugarDef gp ns v ty (Fix _ _ fty x xty t) | fty == ty =
  let x' = freshen ns x
      (bs, def) = case openAll gp (x':ns) (open2 v x' t) of
                    SLam _ bs' d -> (mergeBinders ([x'],xty) bs', d)
                    d            -> ([([x'],xty)], d)
  in Just (True, bs, peelTy bs ty, def)
resugarDef gp ns _ ty t@(Lam {}) =
  case openAll gp ns t of
    SLam _ bs def -> Just (False, bs, peelTy bs ty, def)
    _             -> Nothing
resugarDef _ _ _ _ _ = Nothing

-- | Tipo de retorno que queda al mover binders a la cabeza de un let:
-- quita del tipo una flecha por cada nombre ligado.
peelTy :: [([Name],Ty)] -> Ty -> Ty
peelTy bs ty = go (sum (map (length . fst) bs)) ty
  where go 0 t          = t
        go k (FunTy _ c) = go (k-1) c
        go _ t          = t  -- no debería pasar: la elaboración construye
                             -- el tipo del let a partir de sus binders

--Colores
constColor :: Doc AnsiStyle -> Doc AnsiStyle
constColor = annotate (color Red)
opColor :: Doc AnsiStyle -> Doc AnsiStyle
opColor = annotate (colorDull Green)
keywordColor :: Doc AnsiStyle -> Doc AnsiStyle
keywordColor = annotate (colorDull Green) -- <> bold)
typeColor :: Doc AnsiStyle -> Doc AnsiStyle
typeColor = annotate (color Blue <> italicized)
typeOpColor :: Doc AnsiStyle -> Doc AnsiStyle
typeOpColor = annotate (colorDull Blue)
defColor :: Doc AnsiStyle -> Doc AnsiStyle
defColor = annotate (colorDull Magenta <> italicized)
nameColor :: Doc AnsiStyle -> Doc AnsiStyle
nameColor = id

-- | Pretty printer de nombres (Doc)
name2doc :: Name -> Doc AnsiStyle
name2doc n = nameColor (pretty n)

-- |  Pretty printer de nombres (String)
ppName :: Name -> String
ppName = id

-- | Pretty printer para tipos (Doc)
ty2doc :: Int -> Ty -> Doc AnsiStyle
ty2doc _ NatTy         = typeColor (pretty "Nat")
ty2doc _ UnitTy        = typeColor (pretty "Unit")
ty2doc p (FunTy x y)   = parenIf (p > 0) $ sep [ty2doc 1 x, typeOpColor (pretty "->"), ty2doc 0 y]
ty2doc p (TupleTy x y) = parenIf (p > 1) $ sep [ty2doc 2 x, typeOpColor (pretty "*"),  ty2doc 1 y]
-- | Pretty printer para tipos (String)
ppTy :: Ty -> String
ppTy = render . (ty2doc 0)

c2doc :: Const -> Doc AnsiStyle
c2doc (CNat n) = constColor (pretty (show n))
c2doc CUnit    = constColor (pretty "()")

binary2doc :: BinaryOp -> Doc AnsiStyle
binary2doc Add = opColor (pretty "+")
binary2doc Sub = opColor (pretty "-")

collectApp :: STermTy -> (STermTy, [STermTy])
collectApp = go [] where
  go ts (SApp _ h tt) = go (tt:ts) h
  go ts h = (h, ts)

parenIf :: Bool -> Doc a -> Doc a
parenIf True = parens
parenIf _ = id

-- t2doc at t :: Doc
-- at: debe ser un átomo
-- | Pretty printing de términos (Doc)
t2doc :: Int -> STermTy -> Doc AnsiStyle
t2doc _ (SV _ x) = name2doc x
t2doc _ (SConst _ c) = c2doc c
t2doc p (SLam _ bs t) =
  parenIf (p > 0) $
  sep [sep ([ keywordColor (pretty "fun") ]
            ++ map multibinding2doc bs
            ++ [ opColor(pretty "->") ])
      , nest 2 (t2doc 0 t)]

t2doc p t@(SApp _ _ _) =
  let (h, ts) = collectApp t in
  parenIf (p > 2) $
  t2doc 2 h <+> sep (map (t2doc 3) ts)

t2doc p (SFix _ (f,fty) bs m) =
  parenIf (p > 0) $
  sep [ sep ([ keywordColor (pretty "fix")
             , binding2doc (f, fty) ]
             ++ map multibinding2doc bs
             ++ [ opColor (pretty "->") ])
      , nest 2 (t2doc 0 m)
      ]
t2doc p (SIfZ _ c t e) =
  parenIf (p > 0) $
  sep [keywordColor (pretty "ifz"), nest 2 (t2doc 0 c)
     , keywordColor (pretty "then"), nest 2 (t2doc 0 t)
     , keywordColor (pretty "else"), nest 2 (t2doc 0 e) ]

t2doc p (SPrint _ str Nothing) =
  parenIf (p > 1) $
  sep [keywordColor (pretty "print"), pretty (show str)]

t2doc p (SPrint _ str (Just t)) =
  parenIf (p > 1) $
  sep [keywordColor (pretty "print"), pretty (show str), t2doc 3 t]

t2doc p (SLet _ isRec (v,ty) bs t t') =
  parenIf (p > 0) $
  sep [
    sep ([keywordColor (pretty "let")]
       ++ [keywordColor (pretty "rec") | isRec]
       ++ letBinding2doc (v,ty) bs
       ++ [opColor (pretty "=") ])
  , nest 2 (t2doc 0 t)
  , keywordColor (pretty "in")
  , nest 2 (t2doc 0 t') ]

t2doc _ (STuple _ t u) =
  parens (align (sep [t2doc 0 t <> pretty ",", t2doc 0 u]))

t2doc p (SBinaryOp _ o a b) =
  parenIf (p > 1) $
  t2doc 1 a <+> binary2doc o <+> t2doc 2 b

t2doc p (SUnaryOp _ o a) =
  parenIf (p > 2) $
  unary2doc o <+> t2doc 3 a
  
unary2doc :: UnaryOp -> Doc AnsiStyle
unary2doc Fst = opColor (pretty "fst")
unary2doc Snd = opColor (pretty "snd")

t2doc at (SUnaryOp _ o a) =
  parenIf at $
  unary2doc o <+> t2doc True a

unary2doc :: UnaryOp -> Doc AnsiStyle
unary2doc Fst = opColor (pretty "fst")
unary2doc Snd = opColor (pretty "snd")

binding2doc :: (Name, Ty) -> Doc AnsiStyle
binding2doc (x, ty) =
  parens (sep [name2doc x, pretty ":", ty2doc 0 ty])

-- | Un multibinder: (x y z : τ)
multibinding2doc :: ([Name], Ty) -> Doc AnsiStyle
multibinding2doc (xs, ty) =
  parens (sep (map name2doc xs ++ [pretty ":", ty2doc 0 ty]))

-- | La cabeza de un let: la forma núcleo @(x : τ)@ si no hay binders,
-- o @f (x y : σ) : τ@ si los hay.
letBinding2doc :: (Name, Ty) -> [([Name], Ty)] -> [Doc AnsiStyle]
letBinding2doc (v, ty) [] = [binding2doc (v, ty)]
letBinding2doc (v, ty) bs =
  [name2doc v] ++ map multibinding2doc bs ++ [pretty ":", ty2doc 0 ty]

-- | Pretty printing de términos (String)
pp :: MonadFD4 m => TTerm -> m String
-- Uncomment to use the Show instance for Term
{- pp = show -}
pp t = do
       gdecl <- gets glb
       return (render . t2doc 0 $ openAll fst (map declName gdecl) t)

render :: Doc AnsiStyle -> String
render = unpack . renderStrict . layoutPretty defaultLayoutOptions

-- | Pretty printing de declaraciones
ppDecl :: MonadFD4 m => Decl TTerm -> m String
ppDecl (Decl _ x ty t) = do
  gdecl <- gets glb
  let ns = map declName gdecl
      (isRec, bs, rty, def) = case resugarDef fst ns x ty t of
        Just r  -> r
        Nothing -> (False, [], ty, openAll fst ns t)
  return (render $ sep ([defColor (pretty "let")]
                        ++ [defColor (pretty "rec") | isRec]
                        ++ [name2doc x]
                        ++ map multibinding2doc bs
                        ++ [pretty ":", ty2doc 0 rty, defColor (pretty "=")])
                   <+> nest 2 (t2doc 0 def))
                         

