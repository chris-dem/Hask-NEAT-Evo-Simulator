{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Evolution.ClassicalEvo.MainEvo where

import Control.Exception (assert)
import Control.Monad.IO.Class
import Control.Monad.Logger
import Control.Monad.Reader
import Control.Monad.State.Strict
import Data.Foldable (Foldable (toList))
import Data.Maybe (listToMaybe)
import System.Random.MWC (Gen, GenIO, Variate (uniform), createSystemRandom, save)

-- ----------------------------------------------------------------------------
-- Core Types
-- ----------------------------------------------------------------------------

{- | Static environment threaded through the monad.
Holds the MWC generator and any static user config.
-}
data EvoEnv cfg = EvoEnv
    { _mwcGen :: GenIO
    , _evoConfig :: cfg
    }

{- | Core evolution monad stack:
  Reader  -> static config + MWC gen
  State   -> mutable evolution state (e.g. current generation, stats)
  Logging -> structured log output at multiple levels
  IO      -> required by MWC
-}
newtype EvoM cfg st c a = EvoM
    {runEvoM :: ReaderT (EvoEnv cfg) (StateT (st c) (LoggingT IO)) a}
    deriving
        ( Functor
        , Applicative
        , Monad -- (EvoM cfg st) is a monad
        , MonadIO -- (EvoM cfg st) is a IO Monad
        , MonadState (st c)
        , MonadReader (EvoEnv cfg)
        , MonadLogger
        )

-- ----------------------------------------------------------------------------
-- MonadEvo Constraint
-- ----------------------------------------------------------------------------

class
    (MonadIO m, MonadLogger m, MonadReader (EvoEnv cfg) m) =>
    MonadEvoBase cfg m

class
    (MonadEvoBase cfg m, MonadState (st c) m) =>
    MonadEvo cfg st c m
        | m -> cfg st c

{- | Convenience constraint capturing everything an operator needs.
Write instances against this rather than EvoM directly to preserve
testability — any stack satisfying these constraints will work.
-}
instance MonadEvoBase cfg (EvoM cfg st c)

-- EvoM satisfies MonadEvo out of the box
instance MonadEvo cfg st c (EvoM cfg st c)

-- ----------------------------------------------------------------------------
-- Chromosome
-- ----------------------------------------------------------------------------

{- | A chromosome is a container for genes of type `g`.
Fitness is intentionally excluded — see FitnessFunctionM below.
-}
class Chromosome c g | c -> g where
    toGenes :: c -> [g]
    fromGenes :: [g] -> c
    similarity :: c -> c -> Float

-- ----------------------------------------------------------------------------
-- Operator Type Classes (Monadic)
-- ----------------------------------------------------------------------------

{- | Monadic fitness — useful for IO-based simulators or expensive evaluations.
Logging lets you record evaluation results or flag anomalies.
-}
class FitnessFunctionM f c score cfg st | f c -> score where
    evaluateM :: (MonadEvo cfg st c m) => f -> c -> m score

-- | Monadic selection. RNG lives in the monad via MWC.
class SelectionStrategyM s cfg m score where
    selectM :: (MonadEvoBase cfg m, Ord score) => s -> [(c, score)] -> m (Maybe c)

-- | Monadic crossover. Stochastic operators draw from MWC directly.
class CrossoverOperatorM x cfg c where
    crossoverM :: (MonadEvoBase cfg m, Ord score) => x -> (c, score) -> (c, score) -> m c

-- | Monadic mutation. Can log per-gene changes for later analysis.
class MutationOperatorM mut cfg c where
    mutateM :: (MonadEvoBase cfg m) => mut -> c -> m c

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
