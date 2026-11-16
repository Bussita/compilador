{-# LANGUAGE DeriveFunctor #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE EmptyDataDeriving #-}

{-|
Module      : CEK
Description : 
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental



-}

module CEK where

import Lang 
import Runtime
import MonadFD4

data Frame = 
            KArg Env RTm
            | KClos Val
            | KIfz Env RTm RTm 
            | KBinOpR BinaryOp Val
            | KBinOpL Env BinaryOp RTm
            | KPairL Env RTm -- p (□ , t)
            | KPairR Val     -- (v, □)
            | KFst
            | KSnd
            | KLet Env RTm
            | KPrint String


type Kont = [Frame]
type Env = [Val]
data Val =
            VNat Int
            | VUnit
            | VPair Val Val
            | VClosLam Env RTm -- clos_fun(p, x, t) el indice 0 es siempre x
            | VClosFix Env RTm -- clos_fix(p, f,x, t) el indice 0 es siempre f y el 1 es x
            deriving Show

            
-- actualizacion para el opcional, ahora seek y destroy llevan la profundidad actual.
seek :: MonadFD4 m => RTm -> Env -> Kont -> Int -> m Val -- (p, x, t) 
seek (RPrint msg t) p k d = countTransition >> newMaxDepth (d+1) >> seek t p ( (KPrint msg) : k) (d+1)
seek (RBinOp op t1 t2) p k d = countTransition >> newMaxDepth (d+1) >> seek t1 p ((KBinOpL p op t2) : k) (d+1)
seek (RIfZ t1 t2 t3) p k d = countTransition >> newMaxDepth (d+1) >> seek t1 p ((KIfz p t2 t3) : k) (d+1)
seek (RApp t1 t2) p k d = countTransition >> newMaxDepth (d+1) >> seek t1 p ((KArg p t2) : k) (d+1)
seek (RV i) p k d = countTransition >> if i < length p then destroy (p !! i) k d else failFD4 "Index out of bounds"
seek (RNat n) p k d = countTransition >> destroy (VNat n) k d
seek RUnit p k d = countTransition >> destroy VUnit k d
seek (RPair t1 t2) p k d = countTransition >> newMaxDepth (d+1) >> seek t1 p ((KPairL p t2) : k) (d+1)
seek (RFst t) p k d = countTransition >> newMaxDepth (d+1) >> seek t p ((KFst) : k) (d+1)
seek (RSnd t) p k d = countTransition >> newMaxDepth (d+1) >> seek t p ((KSnd) : k) (d+1)
seek (RLet t1 t2) p k d = countTransition >> newMaxDepth (d+1) >> seek t1 p ((KLet p t2) : k) (d+1)
seek (RLam t) p k d = countTransition >> destroy (VClosLam p t) k d
seek (RFix t) p k d = countTransition >> destroy (VClosFix p t) k d

destroy :: MonadFD4 m => Val -> Kont -> Int -> m Val
destroy v [] d = newMaxDepth d >> return v
destroy v (fr : frs) d = case (v, fr) of
        (VNat n, KPrint s) -> printFD4 (s ++ show n) >> countTransition >> destroy v frs (d-1)
        (VNat n, KBinOpL p op t2) -> countTransition >> seek t2 p ((KBinOpR op v) : frs) d
        (VNat n2, KBinOpR op (VNat n)) -> countTransition >> destroy (VNat (semBinaryOp op n n2)) frs (d-1)
        (VNat 0, KIfz p t1 t2) -> countTransition >> seek t1 p frs (d-1)
        (VNat n, KIfz p t1 t2) -> countTransition >> seek t2 p frs (d-1)
        (f@(VClosLam _ clos), KArg p arg) -> countTransition >> seek arg p (KClos f : frs) d
        (f@(VClosFix _ clos), KArg p arg) -> countTransition >> seek arg p (KClos f : frs) d
        (_, KClos (VClosLam p t)) -> countTransition >> seek t (v : p) frs (d-1)
        (_, KClos c@(VClosFix p t)) -> countTransition >> seek t (v : c : p) frs (d-1)
        (VPair v1 v2, KFst) -> countTransition >> destroy v1 frs (d-1)
        (VPair v1 v2, KSnd) -> countTransition >> destroy v2 frs (d-1)
        (_, KPairL p t) -> countTransition >> seek t p (KPairR v : frs) d
        (_, KPairR v') -> countTransition >> destroy (VPair v' v) frs (d-1)
        (_, KLet p t) -> countTransition >> seek t (v : p) frs (d-1)
        _ -> failFD4 "Error en runtime"

semBinaryOp :: BinaryOp -> Int -> Int -> Int
semBinaryOp Add x y=  x + y
semBinaryOp Sub x y = max 0 (x - y)

{- tuvimos un problema que a veces se registraba uno menos de profundidad máxima.
por ejemplo let x : Nat = 1 + 2 marcaba de profundidad 1 cuando deberia ser 2 (KLet y KBinOpL)
por lo que los cambios en seek que apilaban tuvimos que cambiar newMaxDepth d por newMaxDepth d+1-}