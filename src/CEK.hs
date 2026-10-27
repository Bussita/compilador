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

            
-- ACTUALIZACION OPCIONAL. Seek lleva tres enteros, la cantidad total de transiciones, la profundidad actual y la prof máxima alcanzada.
seek :: MonadFD4 m => RTm -> Env -> Kont -> Int -> Int -> Int -> m (Val, Int, Int) -- (p, x, t) 
seek (RPrint msg t) p k ct prof profMax = seek t p ( (KPrint msg) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RBinOp op t1 t2) p k ct prof profMax = seek t1 p ((KBinOpL p op t2) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RIfZ t1 t2 t3) p k ct prof profMax = seek t1 p ((KIfz p t2 t3) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RApp t1 t2) p k ct prof profMax = seek t1 p ((KArg p t2) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RV i) p k ct prof profMax = if i < length p then destroy (p !! i) k ct prof profMax else error "Index out of bounds"
seek (RNat n) p k ct prof profMax = destroy (VNat n) k ct prof profMax
seek RUnit p k ct prof profMax = destroy VUnit k ct prof profMax
seek (RPair t1 t2) p k ct prof profMax = seek t1 p ((KPairL p t2) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RFst t) p k ct prof profMax = seek t p ((KFst) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RSnd t) p k ct prof profMax = seek t p ((KSnd) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RLet t1 t2) p k ct prof profMax = seek t1 p ((KLet p t2) : k) (ct + 1) (prof + 1) (max profMax (prof + 1))
seek (RLam t) p k ct prof profMax = destroy (VClosLam p t) k ct prof profMax 
seek (RFix t) p k ct prof profMax = destroy (VClosFix p t) k ct prof profMax

destroy :: MonadFD4 m => Val -> Kont -> Int -> Int -> Int -> m (Val, Int, Int)
destroy v [] ct _ profMax = return (v,ct, profMax)
destroy v (fr : frs) ct prof profMax = case (v, fr) of
        (VNat n, KPrint s) -> printFD4 (s ++ show n) >> destroy v frs (ct + 1) (prof - 1) profMax
        (VNat n, KBinOpL p op t2) -> seek t2 p ((KBinOpR op v) : frs) (ct + 1) prof profMax
        (VNat n2, KBinOpR op (VNat n)) -> destroy (VNat (semBinaryOp op n n2)) frs (ct + 1) (prof - 1) profMax
        (VNat 0, KIfz p t1 t2) -> seek t1 p frs (ct + 1) (prof - 1) profMax
        (VNat n, KIfz p t1 t2) -> seek t2 p frs (ct + 1) (prof - 1) profMax
        (f@(VClosLam _ clos), KArg p arg) -> seek arg p (KClos f : frs) (ct + 1) (prof - 1) profMax
        (f@(VClosFix _ clos), KArg p arg) -> seek arg p (KClos f : frs) (ct + 1) (prof - 1) profMax
        (_, KClos (VClosLam p t)) -> seek t (v : p) frs (ct + 1) (prof - 1) profMax
        (_, KClos c@(VClosFix p t)) -> seek t (v : c : p) frs (ct + 1) (prof - 1) profMax
        (VPair v1 v2, KFst) -> destroy v1 frs (ct + 1) (prof - 1) profMax
        (VPair v1 v2, KSnd) -> destroy v2 frs (ct + 1) (prof - 1) profMax
        (_, KPairL p t) -> seek t p (KPairR v : frs) (ct + 1) prof profMax
        (_, KPairR v') -> destroy (VPair v' v) frs (ct + 1) (prof - 1) profMax
        (_, KLet p t) -> seek t (v : p) frs (ct + 1) (prof - 1) profMax
        _ -> failFD4 "Error en runtime"

semBinaryOp :: BinaryOp -> Int -> Int -> Int
semBinaryOp Add x y=  x + y
semBinaryOp Sub x y = max 0 (x - y)