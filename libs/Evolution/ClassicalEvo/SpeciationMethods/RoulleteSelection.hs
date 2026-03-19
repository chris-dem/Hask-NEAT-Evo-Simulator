{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Evolution.ClassicalEvo.SpeciationMethods.RoulleteSelection where

import Control.Exception (assert)
import Control.Monad.IO.Class
import Control.Monad.Logger
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Foldable (Foldable (toList))
import Data.Maybe (listToMaybe)
import System.Random.MWC (Gen, GenIO, Variate (uniform), createSystemRandom, save)



class DistributionNormaliser norm where
    normalise :: (Traversable t, Floating f, RealFrac f) => norm f -> t f -> t f

data PDNorm f = PDNorm
    deriving (Show)

instance DistributionNormaliser PDNorm where
    normalise _ pop = (/ sm) <$> pop
      where
        sm = sum pop

newtype SoftMaxD f = SoftMaxD
    { minB :: forall f. (RealFrac f, Floating f) => f
    }

instance DistributionNormaliser SoftMaxD where
    normalise (SoftMaxD{minB}) pop = (/ sm) <$> pop
      where
        maxEl = maximum pop
        popNeg = exp . (\x -> max (x - maxEl) (-minB)) <$> pop
        sm = sum popNeg

newtype RouletteSelection w f = RS
    { normMethod :: (DistributionNormaliser w) => w f
    }

newtype RouletteSelection w f = RS
    { normMethod :: (DistributionNormaliser w) => w f
    , diffThreshold :: Float
    }

instance
    ( MonadEvoBase fg m
    , Variate score
    , Floating score
    , RealFrac score
    , DistributionNormaliser w
    ) =>
    SelectionStrategyM (RouletteSelection w score) fg m score
    where
    selectM :: RouletteSelection w score -> [(c, score)] -> m (Maybe c)
    selectM (RS norm) pop = do
        gen <- asks _mwcGen
        r <- liftIO (uniform gen :: IO score)
        let _ = assert $ (0 <= r) && (r <= 1)
        let popNormWeights = scanl1 (+) $ normalise norm $ snd `map` pop
        let fx = zipWith (\l (a, b) -> (a, l)) popNormWeights pop
        return $ (fst <$>) . listToMaybe $ dropWhile ((r >) . snd) fx
