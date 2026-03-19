{-# LANGUAGE ExistentialQuantification #-}

module Evolution.ClassicalEvo.FixedNN where

import Control.Exception (assert)
import Data.Foldable (foldrM)
import Evolution.ClassicalEvo.MainEvo
import Numeric.LinearAlgebra

class ActivateClass f where
    activate :: f -> Vector R -> Vector R
    actSize :: f -> Int -> Maybe Int

data Actionable = forall a. (Show a, ActivateClass a) => MkActionable a

instance ActivateClass Actionable where
    activate (MkActionable f) = activate f
    actSize (MkActionable f) = actSize f

instance Show Actionable where
    show (MkActionable f) = show f

data Act = Sigmoid | Tanh | Identity | ReLU | LReLU R | ELU R
    deriving (Show)

data Layer = Layer
    { weights :: Matrix R
    , bias :: Vector R
    }
    deriving (Show)

data Chain a = Single a | ConsChain a (Chain a)
    deriving (Show, Functor, Foldable)

instance Semigroup (Chain a) where
    Single a <> b = ConsChain a b
    ConsChain a r <> b = ConsChain a (r Prelude.<> b)

instance Applicative Chain where
    pure = Single

    Single f <*> b = f <$> b
    ConsChain f r <*> b = (f <$> b) Prelude.<> (r <*> b)

instance Monad Chain where
    Single e >>= m = m e
    ConsChain e r >>= m = m e Prelude.<> (r >>= m)

newtype DenseNNAgent = DenseNNAgent (Chain Actionable)
    deriving (Show)

normalisedSigmoid :: (Ord a, Floating a) => a -> a
normalisedSigmoid x
    | x >= 0 = 1 / (1 + exp (-x))
    | otherwise = exp x / (1 + exp x)

elu :: (Ord a, Floating a) => a -> a -> a
elu a x
    | x > 0 = x
    | otherwise = a * (exp x - 1)

instance ActivateClass Act where
    activate Sigmoid = cmap normalisedSigmoid
    activate Tanh = cmap tanh
    activate Identity = id
    activate ReLU = cmap (max 0)
    activate (LReLU a) = cmap (\x -> max 0 x + (-a) * min 0 x)
    activate (ELU a) = assert (a > 0) . cmap $ elu a

    actSize _ = Just

instance ActivateClass Layer where
    activate (Layer w b) x = w #> x + b
    actSize (Layer w _) x = if a == x then Just b else Nothing
      where
        (a, b) = size w

mkLayer :: Matrix R -> Vector R -> Maybe Layer
mkLayer w b
    | snd (size w) == size b = Just $ Layer w b
    | otherwise = Nothing

instance ActivateClass DenseNNAgent where
    activate (DenseNNAgent a) f = foldr activate f a
    actSize (DenseNNAgent a) x = foldrM actSize x a

