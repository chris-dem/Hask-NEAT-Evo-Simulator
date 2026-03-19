module Models.ModelClass where

import Numeric.LinearAlgebra as NL

class Model m where
    apply :: m R -> NL.Vector R -> (m R, NL.Vector R)
    encode :: m R -> R
