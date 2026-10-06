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
import Control.Monad.FD4

data Frame = 
            KArg Env RTm
            | KClos Val -- El valor es una clausura
            | KIfz Env RTm RTm
            | KBinOpR BinOp Val
            | KBinOpL Env BinOp RTm
            | KPairL Env RTm -- p (□ , t)
            | KPairR Val     -- (v, □)
            | KFst
            | KSnd
            | KLet 


type Kont = [Frame]
type Env = [Val]
data Val =
            VNat Int
            | VUnit
            | VPair Val Val
            | VClosLam Env RTm -- clos_fun(p, x, t) el indice 0 es siempre x
            | VClosFix Env RTm -- clos_fix(p, f,x, t) el indice 0 es siempre f y el 1 es x

seek :: MonadFD4 m => RTm -> Env -> Kont -> m Val

destroy :: MonadFD4 m => Val -> Kont -> m Val