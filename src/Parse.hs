{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use <$>" #-}
{-|
Module      : Parse
Description : Define un parser de términos FD40 a términos fully named.
Copyright   : (c) Mauro Jaskelioff, Guido Martínez, 2020.
License     : GPL-3
Maintainer  : mauro@fceia.unr.edu.ar
Stability   : experimental

-}

module Parse (tm, Parse.parse, decl, runP, P, program, tyIdentifier) where

import Prelude hiding ( const )
import Lang hiding (getPos)
import Common
import Text.Parsec hiding (runP,parse)
--import Data.Char ( isNumber, ord )
import qualified Text.Parsec.Token as Tok
import Text.ParserCombinators.Parsec.Language --( GenLanguageDef(..), emptyDef )
import qualified Text.Parsec.Expr as Ex
import Text.Parsec.Expr (Operator, Assoc)
import Control.Monad.Identity (Identity)

type P = Parsec String ()

-----------------------
-- Lexer
-----------------------
-- | Analizador de Tokens
lexer :: Tok.TokenParser u
lexer = Tok.makeTokenParser langDef

langDef :: LanguageDef u
langDef = emptyDef {
         commentLine    = "#",
         reservedNames = ["let", "rec","fun", "fix", "then", "else","in",
                           "ifz", "print","Nat","type", "Unit","fst","snd"],
         reservedOpNames = ["->",":","=","+","-", "*"]
        }

whiteSpace :: P ()
whiteSpace = Tok.whiteSpace lexer

natural :: P Integer 
natural = Tok.natural lexer

stringLiteral :: P String
stringLiteral = Tok.stringLiteral lexer

parens :: P a -> P a
parens = Tok.parens lexer

identifier :: P String
identifier = Tok.identifier lexer

reserved :: String -> P ()
reserved = Tok.reserved lexer

reservedOp :: String -> P ()
reservedOp = Tok.reservedOp lexer

tyIdentifier :: P String
tyIdentifier = Tok.lexeme lexer $ do
  c  <- upper
  cs <- many (identLetter langDef)
  return (c:cs)

-----------------------
-- Parsers
-----------------------

num :: P Int
num = fromInteger <$> natural

var :: P Name
var = identifier

getPos :: P Pos
getPos = do pos <- getPosition
            return $ Pos (sourceLine pos) (sourceColumn pos)

tyCustom :: P STy
tyCustom = do
            name <- tyIdentifier
            return (CustomType name)

tyVar :: P STy
tyVar = do
          ap <- Tok.symbol lexer "'"
          name <- identifier
          return (SVarTy (ap ++ name))

tyatom :: P STy
tyatom = (reserved "Nat" >> return SNatTy)
         <|> (reserved "Unit" >> return SUnitTy)
         <|> tyVar
         <|> tyCustom
         <|> parens typeP

tyFactor :: P STy
tyFactor = try (do
            x <- tyatom
            reservedOp "*"
            y <- tyFactor
            return (STupleTy x y))
            <|> tyatom

typeP :: P STy
typeP = try (do 
          x <- tyFactor
          reservedOp "->"
          y <- typeP
          return (SFunTy x y))
      <|> tyFactor
          
const :: P Const
const = CNat <$> num 

-- La etiqueta y el argumento son opcionales: un @print "msg"@ (o un @print@
-- pelado) sin aplicar es azúcar para @fun (x:Nat) -> print "msg" x@ (se
-- η-expande en la elaboración). El argumento debe ser atómico, y print no
-- es un átomo: dentro de otra expresión va entre paréntesis, p. ej.
-- @print "a" (print "b" 3)@ o @g (print)@.
printOp :: P STerm
printOp = do
  i <- getPos
  reserved "print"
  str <- option "" stringLiteral
  a <- optionMaybe atom
  return (SPrint i str a)

binary :: String -> BinaryOp -> Assoc -> Operator String () Identity STerm
binary s f = Ex.Infix (reservedOp s >> return (SBinaryOp NoPos f))

table :: [[Operator String () Identity STerm]]
table = [ [binary "+" Add Ex.AssocLeft,
          binary "-" Sub Ex.AssocLeft]]

expr :: P STerm
expr = Ex.buildExpressionParser table tm

atom :: P STerm
atom = (flip SConst <$> const <*> getPos)
       <|> flip SV <$> var <*> getPos
       <|> parens parensOptions


atom' :: P STerm
atom' = unaryOp    
        <|> atom

-- parsea un par (variable : tipo)
binding :: P (Name, Maybe STy)
binding = do v <- var
             ty <- annot
             return (v, ty)

-- parsea un multibinder entre paréntesis: (x y z : tipo)
multibinding :: P ([Name], Maybe STy)
multibinding = parens $
  do vs <- many1 var
     ty <- annot
     return (vs, ty)

-- parsea una lista (posiblemente vacía) de multibinders
binders :: P [([Name], Maybe STy)]
binders = many multibinding

lam :: P STerm
lam = do i <- getPos
         reserved "fun"
         bs <- many1 multibinding
         reservedOp "->"
         t <- expr
         return (SLam i bs t)

-- Nota el parser app también parsea un solo atom.
app :: P STerm
app = do i <- getPos
         f <- atom'
         args <- many atom'
         return (foldl (SApp i) f args)

ifz :: P STerm
ifz = do i <- getPos
         reserved "ifz"
         c <- expr
         reserved "then"
         t <- expr
         reserved "else"
         e <- expr
         return (SIfZ i c t e)

fix :: P STerm
fix = do i <- getPos
         reserved "fix"
         (f, fty) <- parens binding
         bs <- many1 multibinding
         reservedOp "->"
         t <- expr
         return (SFix i (f,fty) bs t)

-- Parsea la "cabeza" de un let (término o declaración):
-- el flag rec, el nombre con su tipo, y los binders si es una función.
--   let (x : τ) = ...            (forma núcleo)
--   let [rec] x : τ = ...
--   let [rec] f (x y : σ) (z : σ') : τ = ...
letHead :: P (Bool, (Name, Maybe STy), [([Name], Maybe STy)])
letHead = do
  isRec <- option False (True <$ reserved "rec")
  core isRec <|> sugared isRec
  where
    core isRec = do (v, ty) <- parens binding
                    return (isRec, (v, ty), [])
    sugared isRec = do v <- var
                       bs <- binders
                       ty <- annot
                       return (isRec, (v, ty), bs)

letexp :: P STerm
letexp = do
  i <- getPos
  reserved "let"
  (isRec, vty, bs) <- letHead
  reservedOp "="
  def <- expr
  reserved "in"
  body <- expr
  return (SLet i isRec vty bs def body)

unaryOp :: P STerm
unaryOp = parseFst <|> parseSnd

parseFst :: P STerm
parseFst = do
  i <- getPos
  reserved "fst"
  t <- atom
  return (SUnaryOp i Fst t)

parseSnd :: P STerm
parseSnd = do
  i <- getPos
  reserved "snd"
  t <- atom
  return (SUnaryOp i Snd t)

tupleBody :: P STerm
tupleBody = do
  i<-getPos
  t1 <- expr
  _ <- Tok.symbol lexer ","
  t2 <- expr
  return (STuple i t1 t2)

parensOptions :: P STerm
parensOptions = (try tupleBody <|> expr) <|> (flip SConst <$> (return CUnit) <*> getPos)

-- | Parser de términos
tm :: P STerm
tm = app <|> lam <|> ifz <|> printOp <|> fix <|> letexp

-- | Parser de declaraciones. El tipo declarado es obligatorio:
-- no se aceptan declaraciones sin tipo (@let x = t@).
decl :: P SDecl
decl = letDecl <|> typeDecl

annot :: P (Maybe STy)
annot = optionMaybe (reservedOp ":" *> typeP)

typeDecl :: P SDecl
typeDecl = do
     i <- getPos
     reserved "type"
     name <- tyIdentifier
     _ <- reservedOp "="
     tipoDelName <- typeP
     return (STypeDecl i name tipoDelName)

letDecl :: P SDecl
letDecl = do
     i <- getPos
     reserved "let"
     (isRec, (v, ty), bs) <- letHead
     reservedOp "="
     t <- expr
     return (SDecl i isRec v bs ty t)

-- | Parser de programas (listas de declaraciones)
program :: P [SDecl]
program = many decl

-- Corre un parser, chequeando que se pueda consumir toda la entrada
runP :: P a -> String -> String -> Either ParseError a
runP p s filename = runParser (whiteSpace *> p <* eof) () filename s

--para debugging en uso interactivo (ghci)
parse :: String -> STerm
parse s = case runP expr s "" of
            Right t -> t
            Left _e -> error ("no parse: " ++ show s)
