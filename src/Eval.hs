{-|
Module      : Eval
Description : Evalúa un término siguiendo la semántica big-step
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

Este módulo evaluá términos siguiendo la semántica big-step (estrategia CBV)
-}

module Eval where

import Common ( abort )
import Lang
import Subst ( subst2, subst )
import MonadFD4 ( MonadFD4, lookupDecl, failFD4, printFD4 )
import PPrint ( ppName, pp )

-- | Semántica de operadores binarios
semBinaryOp :: BinaryOp -> Int -> Int -> Int
semBinaryOp Add x y=  x + y
semBinaryOp Sub x y = max 0 (x - y)


-- | Evaluador de términos CBV
eval ::  MonadFD4 m => TTerm -> m TTerm
eval (V _ (Global nm)) = do
  -- unfold and keep going
  mtm <- lookupDecl nm
  case mtm of
    Nothing -> failFD4 $ "Error de ejecución: variable no declarada: " ++ ppName nm
    Just t -> eval t

eval (App _p l r) = do
     le <- eval l
     re <- eval r
     case (le, re) of
        (Lam _ _y _ m, n) ->
           eval (subst n m)
        (ff@(Fix _ _f _ _ _ t), n) ->
           eval (subst2 ff n t)
        _ ->
           abort("Error de tipo en runtime " ++ show (le, re))
eval (Print _p str t) = do
        te <- eval t
        case te of
          Const _ (CNat n) -> do printFD4 (str++show n)
                                 return te
          _                -> abort "Error de tipo en runtime! : Print"
eval (BinaryOp p op t u) = do
        te <- eval t
        ue <- eval u
        case (te,ue) of
          (Const _ (CNat n), Const _ (CNat m)) -> return $ Const p (CNat (semBinaryOp op n m))
          _       -> do pt <- pp te
                        abort $ "Error de tipo en runtime!: BinaryOp "++ pt
eval (UnaryOp _ op t) = do
        te <- eval t
        case te of
          Tuple _ t1 t2 -> case op of
                              Fst -> return t1
                              Snd -> return t2
          _             -> do pt <- pp te
                              abort $ "Error de tipo en runtime!: UnaryOp "++ pt
eval (IfZ _p c t e) = do
     ce <- eval c
     case ce of
       Const _ (CNat 0) -> eval t
       Const _ (CNat _) -> eval e
       _c' -> abort "Error de tipo en runtime!: IfZ"
eval (Let _ _ _ m n) = do
    v <- eval m
    eval (subst v n)
eval (Tuple p t u) = do
    te <- eval t
    ue <- eval u
    return (Tuple p te ue)
-- nada más para reducir
eval t = return t
