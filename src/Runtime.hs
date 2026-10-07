{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE EmptyDataDeriving #-}

{-|
Module      : Runtime
Description : 
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental



-}

module Runtime where

import Lang 

data RTm =
            RV Int --  ́ındice de de Bruijn
            | RNat Int
            | RUnit
            | RLam RTm -- cuerpo bajo un indice
            | RApp RTm RTm
            | RPrint String RTm
            | RBinOp BinaryOp RTm RTm
            | RFix RTm -- cuerpo bajo dos indices
            | RIfZ RTm RTm RTm
            | RLet RTm RTm -- cuerpo bajo un indice
            | RPair RTm RTm
            | RFst RTm
            | RSnd RTm
            deriving Show


-- Module = [Decl TTerm]
lower :: Module -> RTm
lower = go []
  where
    go _  []                  = RUnit
    go gs (Decl pos name ty body : ds) = RLet (lowerTm gs 0 body) (go (name : gs) ds) -- gs sera el listado de nombres globales que voy teniendo

globalIndex :: Name -> [Name] -> Maybe Int
globalIndex _ []       = Nothing
globalIndex x (g : gs)
  | x == g    = Just 0
  | otherwise = case globalIndex x gs of
      Just i  -> Just (i + 1)
      Nothing -> Nothing

lowerTm :: [Name] -> Int -> TTerm -> RTm -- gs, ultimo indice, cuerpo, devuelve el rtm
lowerTm _  _ (V _ (Bound i))  = RV i
lowerTm _  _ (V _ (Free _))   = error "lower: free variable"
lowerTm gs d (V _ (Global x)) =
  case globalIndex x gs of        
    Just p  -> RV (d + p)
    Nothing -> error ("lower: global no declarada " ++ x)
lowerTm gs d (Const _ c) = case c of
    CNat n  -> RNat n
    CUnit   -> RUnit
lowerTm gs d (Lam _ _ _ (Sc1 t))     = RLam (lowerTm gs (d + 1) t)
lowerTm gs d (App _ t1 t2)           = RApp (lowerTm gs d t1) (lowerTm gs d t2)
lowerTm gs d (Print _ msg t)         = RPrint msg (lowerTm gs d t)
lowerTm gs d (BinaryOp _ op t1 t2)   = RBinOp op (lowerTm gs d t1) (lowerTm gs d t2)
lowerTm gs d (Fix _ _ _ _ _ (Sc2 t))     = RFix (lowerTm gs (d + 2) t)
lowerTm gs d (IfZ _ t1 t2 t3)        = RIfZ (lowerTm gs d t1) (lowerTm gs d t2) (lowerTm gs d t3)
lowerTm gs d (Let _ _ _ t1 (Sc1 t2)) = RLet (lowerTm gs d t1) (lowerTm gs (d + 1) t2)
lowerTm gs d (Tuple _ t1 t2)         = RPair (lowerTm gs d t1) (lowerTm gs d t2)
lowerTm gs d (UnaryOp _ Fst t)         = RFst (lowerTm gs d t)
lowerTm gs d (UnaryOp _ Snd t)         = RSnd (lowerTm gs d t)
