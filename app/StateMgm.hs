{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module StateMgm where

import Boid
import Config
import Control.Monad.Primitive
import Control.Monad.State.Lazy
import Control.Monad
import GHC.Generics
import Graphics.Gloss.Data.Vector (mulSV, unitVectorAtAngle)
import Lens.Micro
import Lens.Micro.Mtl
import Lens.Micro.TH
import System.Random.MWC

data AppState = AppState
    { _boids :: [Boid]
    , _sysCfg :: SimConfig
    , _seed :: System.Random.MWC.Seed
    }

makeLenses ''AppState

createSlimes :: (PrimMonad m) => SimConfig -> Gen (PrimState m) -> m [Boid]
createSlimes args g = replicateM (args ^. numBoids) (genBoid g)
  where
    (w, h) = args ^. winDims
    genBoid g = do
        x <- uniformRM (0, w) g
        y <- uniformRM (0, h) g
        theta <- unitVectorAtAngle <$> uniformRM (0, 2 * pi) g
        speed <- uniformRM (0.1, args ^. maxSpeed) g
        return Boid{_speed = speed `mulSV` theta, _pos = (x, y)}

initAppState :: SimConfig -> IO AppState
initAppState args = do
    g <- createSystemRandom
    b <- createSlimes args g
    s <- save g
    return AppState{_boids = b, _sysCfg = args, _seed = s}

stepAppST :: Float -> AppState -> IO AppState
stepAppST dt = execStateT mainStep
  where
    mainStep :: StateT AppState IO ()
    mainStep = do
        cfg <- use sysCfg
        currSeed <- use seed
        g <- restore currSeed
        b <- use boids
        updatedBoids <- mapM (updateBoid dt g cfg) b
        boids .= updatedBoids
        s <- save g
        seed .= s

-- g <- restore $ st ^. seed
-- return _
