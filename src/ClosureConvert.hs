-- | Completar según el apunte de conversión de clausuras.
module ClosureConvert (runCC) where

import Lang
import IR
import Subst
import Data.List (nub)

import Control.Monad.State
import Control.Monad.Writer


-- StateT es un transformador, que toma una monada y le agrega el estado
-- en nuestro caso el estado es el Int y la monada de abajo obvio el Write
-- el Writer escribe en la lista esa que se le pasa, usando tell
-- el contador se lee con get y se actualiza con put
-- evalStateT :: StateT s m a -> s -> m a
-- runWriter :: Writer w a -> (a, w) resultado y lo que se fue acumulando
-- en ambas, el a es Ir de la closureConvert

type CC = StateT Int (Writer [IrDecl])

fresh :: String -> CC Name
fresh prefijo = do
  n <- get              -- leo el contador
  put (n + 1)           -- lo incremento
  return ("$" ++ prefijo ++ show n)

capturas :: TTerm -> [Name]
capturas ttm = nub (go ttm)
    where 
      go (V _ (Free n))            = [n] 
      go (V _ (Bound n))           = []
      go (V _ (Global n))          = []
      go (Const _ _)               = []
      go (Lam _ _ _ (Sc1 t))     = go t
      go (Fix _ _ _ _ _ (Sc2 t)) = go t
      go (App _ t1 t2)             = go t1 ++ go t2
      go (Let _ _ _ e (Sc1 t))   = go e ++ go t
      go (Print _ _ t)             = go t
      go (IfZ _ c t1 t2)           = go c ++ go t1 ++ go t2
      go (Tuple _ t1 t2)           = go t1 ++ go t2
      go (UnaryOp _ _ t)           = go t
      go (BinaryOp _ _ t1 t2)      = go t1 ++ go t2


-- type Module = [Decl TTerm] 
-- Decl { declPos, declName, declTy, declBody }

-- Va de termino a IR, me imagino que el Int del state debe ser que ??
-- Ver uso de la monada Writer y StateT

-- aca Ir es el resultado, o el tipo del valor que debe devolver, lo otro es la monada
-- podriamos poner CC Ir

--ACTUALIZACIÓN: Después de la consulta decidimos que TODO sea un IrValue, esto en principio
-- pensamos que nos va a hacer las cosas más fáciles, a costa de hacer más Pack/Unpack en el
-- código compilado.
closureConvert :: [(Name, Ir)] -> TTerm -> StateT Int (Writer [IrDecl]) Ir
closureConvert env (V _ (Free x)) = case lookup x env of
                                      Just ir -> return ir
                                      Nothing -> error ("variable sin entorno: " ++ x)
closureConvert _ (V _ (Bound x)) = error "No debería llegar acá"
closureConvert _ (V _ (Global x)) = return (IrGlobal x)
closureConvert _ (Const _ c) = case c of
                                  CNat n -> return (IrPack IrInt (IrConst c))
                                  CUnit  -> return (IrPack IrUnitTy (IrUnit))
closureConvert env t@(Lam _ name _ sc) = do
                                      -- pedimos nombres para self code y la x de lambda x.
                                      -- guiado por el vercel.
                                      nombreArg <- fresh name
                                      self <- fresh "self"
                                      code <- fresh "code"
                                      -- abrimos el termino
                                      let cuerpo = open nombreArg sc
                                      -- AHORA tenemos que armar los dos entornos, el entorno
                                      -- para el código interno y el entorno para este nivel.

                                      -- Vamos con el entorno interno, donde por CONVENCIÓN el primer valor es
                                      -- su propio argumento, mientras que los demas son sus capturas, por lo tanto
                                      -- debe acceder a ellas. 
                                      -- Ponemos desde 1 los IrAccess por lo que dice el apunte.
                                      let fvs = capturas t
                                      let entornoInterno = (nombreArg, IrVar nombreArg) : [(nombre,IrAccess (IrVar self) IrValue i ) | (nombre,i) <- zip fvs [1..]]

                                      -- convertimos la clausura del cuerpo de la función con el entorno interno.
                                      cuerpo' <- closureConvert entornoInterno cuerpo 

                                      -- una vez ya convertimos todas las clausuras de nuestro código, nos toca declarar la funcion.
                                      -- notemos que el emit de C.hs usa todos estos datos para crear la signatura, por ejemplo, y
                                      -- escribir el código de la función.
                                      tell [IrFun code IrValue [(self, IrClo), (nombreArg, IrValue)] cuerpo']
                                      
                                      -- ahora tenemos que hacer el otro entorno, el de afuera. Como podemos ser una funcion interior
                                      -- entonces tenemos que restaurar el entorno con NUESTRAS capturas.
                                      let leer v = maybe (error ("Captura sin entorno (raro o lo estamos pasando mal): " ++ v)) id (lookup v env)
                                      -- tenemos que packear porque estamos creando un valor de un tipo.
                                      return (IrPack IrClo (MkClosure code (map leer fvs)))
{-
Todo lam se compila a un mkclosure
Toda funcion que tenia en mi programa pasa a ser una clausura incluso aunque no haya freevars que capturar
La lista de argumentos se llena cuando se HACE LA CLAUSURA (NO EN LA APLICACION)

SIEMPRE EN LA DECLARACION SE DEVUELVE
VER EL VERCEL EJEMPLO HOISTING SUMA


A PARTIR DE LA VARIABLE LIBRE SON DOS ENTORNOS:
1. COMO ACCEDO A ESAS VARIABLES LIBRES EN ESTE NIVEL
2. LE AGREGO EL ARGUMENTO AL ENTORNO
VER EL VERCEL
-}
closureConvert env (App _ f arg) = do
                                -- sabemos que f es una clausura empaquetada ahora.
                                f' <- closureConvert env f
                                arg' <- closureConvert env arg
                                c <- fresh "c" -- truco del let.
                                -- tenemos que hacer UnPack f' para que el la compilación de ese Let
                                -- "sepa" o castee ese término a una función.
                                -- El let es para que no se generen emitan dos códigos de la función.
                                return (IrLet c IrClo (IrUnpack IrClo f') (IrCall (IrAccess (IrVar c) IrFunTy 0) [IrVar c, arg'] IrValue))
closureConvert env (Print _ s t) = do
                                  t' <- closureConvert env t
                                  return (IrPack IrInt (IrPrint s (IrUnpack IrInt t')))
closureConvert env (BinaryOp _ op l r) = do
                                        l' <- closureConvert env l
                                        r' <- closureConvert env r
                                        return (IrPack IrInt (IrBinaryOp op (IrUnpack IrInt l') (IrUnpack IrInt r')))
closureConvert env t@(Fix _ f _ x _ sc2) = do
                                          -- nos guiamos con Lam.
                                            f' <- fresh f
                                            x' <- fresh x

                                            self <- fresh "self"
                                            code <- fresh "code"
                                            -- ahora abrimos, esta vez con open 2.

                                            let cuerpo = open2 f' x' sc2
                                            -- le calculamos las capturas
                                            let fvs = capturas t

                                            let accesos = [(nombre,IrAccess (IrVar self) IrValue i ) | (nombre,i) <- zip fvs [1..]]
                                            -- armamos el entorno, ahora con dos variables internas
                                            -- aca es importante ver que en la función de adentro, f ya tiene el valor self calculado.
                                            let interno = (x', IrVar x') : (f', IrPack IrClo (IrVar self)) : accesos

                                            -- ahora si convertimos el cuerpo, para después poder devolverlo.
                                            cuerpo' <- closureConvert interno cuerpo

                                            -- escribimos la declaración en la mónada.
                                            tell [IrFun code IrValue [(self, IrClo), (x', IrValue)] cuerpo']

                                            let leer v = maybe (error ("Captura sin entorno (raro o lo estamos pasando mal): " ++ v)) id (lookup v env)
                                            return (IrPack IrClo (MkClosure code (map leer fvs)))




closureConvert env (IfZ _ c t e) = do
                                c' <- closureConvert env c
                                t' <- closureConvert env t
                                e' <- closureConvert env e
                                return (IrIfZ (IrUnpack IrInt c') t' e' IrValue)
closureConvert env (Let _ name _ e sc) = do
                                          nombreExpr <- fresh name
                                          e' <- closureConvert env e
                                          let opened = open nombreExpr sc
                                          t' <- closureConvert ((nombreExpr, IrVar nombreExpr) : env) opened
                                          return (IrLet nombreExpr IrValue e' t')
closureConvert env (UnaryOp _ op t) = do
                                t' <- closureConvert env t
                                case op of
                                  Fst -> return (IrFst (IrUnpack IrPairTy t'))
                                  Snd -> return (IrSnd (IrUnpack IrPairTy t'))
closureConvert env (Tuple _ l r) = do
                                l' <- closureConvert env l
                                r' <- closureConvert env r
                                return (IrPack IrPairTy (IrPair l' r'))


runCC :: Module -> IrDecls
-- debe devolver un IrDecls que tiene un IrFun por cada fun o fix y un IrVal por cada declaracion global
-- osea lo que entiendo es que tenemos que ir recorriendo las declaraciones, supongo que ver su body
runCC modulo = let  (cuerpos, funs) = runWriter (evalStateT (mapM (closureConvert [] . declBody) modulo) 0)
                    vals = zipWith (\d b -> IrVal (declName d) IrValue b) modulo cuerpos
               in IrDecls (funs ++ vals)

-- que toma runWriter? 
-- toma un writer con [IrDecl] (la lista de decls que se va escribiendo) y Ir (nuestro a)
-- pero deberia ser un [IrDecl] el a ??


