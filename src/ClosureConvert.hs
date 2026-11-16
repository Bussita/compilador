-- | Completar según el apunte de conversión de clausuras.
module ClosureConvert (runCC) where

import Lang (Module)
import IR (IrDecls)

runCC :: Module -> IrDecls
runCC _ = error "runCC: implementar conversión de clausuras y hoisting"
