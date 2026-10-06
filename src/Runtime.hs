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


-- Module = [Decl TTerm]
lower :: Module -> RTm
lower [] = RUnit
lower (Decl _ _ _ t : ds) = undefined


