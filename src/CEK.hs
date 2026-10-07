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

            

seek :: MonadFD4 m => RTm -> Env -> Kont -> m Val -- (p, x, t) 
seek (RPrint msg t) p k = seek t p ( (KPrint msg) : k)
seek (RBinOp op t1 t2) p k = seek t1 p ((KBinOpL p op t2) : k)
seek (RIfZ t1 t2 t3) p k = seek t1 p ((KIfz p t2 t3) : k)
seek (RApp t1 t2) p k = seek t1 p ((KArg p t2) : k)
seek (RV i) p k = if i < length p then destroy (p !! i) k else error "Index out of bounds"
seek (RNat n) p k = destroy (VNat n) k
seek RUnit p k = destroy VUnit k
seek (RPair t1 t2) p k = seek t1 p ((KPairL p t2) : k)
seek (RFst t) p k = seek t p ((KFst) : k)
seek (RSnd t) p k = seek t p ((KSnd) : k)
seek (RLet t1 t2) p k = seek t1 p ((KLet p t2) : k)
seek (RLam t) p k = destroy (VClosLam p t) k
seek (RFix t) p k = destroy (VClosFix p t) k

destroy :: MonadFD4 m => Val -> Kont -> m Val
destroy v [] = return v
destroy v (fr : frs) = case (v, fr) of
        (VNat n, KPrint s) -> printFD4 (s ++ show n) >> destroy v frs
        (VNat n, KBinOpL p op t2) -> seek t2 p ((KBinOpR op v) : frs)
        (VNat n2, KBinOpR op (VNat n)) -> destroy (VNat (semBinaryOp op n n2)) frs
        (VNat 0, KIfz p t1 t2) -> seek t1 p frs
        (VNat n, KIfz p t1 t2) -> seek t2 p frs
        (f@(VClosLam _ clos), KArg p arg) -> seek arg p (KClos f : frs)
        (f@(VClosFix _ clos), KArg p arg) -> seek arg p (KClos f : frs)
        (_, KClos (VClosLam p t)) -> seek t (v : p) frs
        (_, KClos c@(VClosFix p t)) -> seek t (v : c : p) frs
        (VPair v1 v2, KFst) -> destroy v1 frs 
        (VPair v1 v2, KSnd) -> destroy v2 frs 
        (_, KPairL p t) -> seek t p (KPairR v : frs)
        (_, KPairR v') -> destroy (VPair v' v) frs
        (_, KLet p t) -> seek t (v : p) frs
        _ -> failFD4 "Error en runtime"

semBinaryOp :: BinaryOp -> Int -> Int -> Int
semBinaryOp Add x y=  x + y
semBinaryOp Sub x y = max 0 (x - y)