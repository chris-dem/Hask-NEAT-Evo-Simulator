{-# LANGUAGE TemplateHaskell #-}

module Boid where

import Config
import Control.Monad.Primitive
import Control.Monad.Random
import Data.Bifunctor (Bifunctor (bimap))
import Graphics.Gloss
import Graphics.Gloss.Data.Point.Arithmetic qualified as PA
import Graphics.Gloss.Data.Vector
import Lens.Micro
import Lens.Micro.TH (makeLenses)
import System.Random.MWC

data Boid = Boid
    { _pos :: Point
    , _speed :: Point
    }

makeLenses ''Boid

withinBounds :: SimConfig -> Point -> Bool
withinBounds s (x, y) = x >= 0 && x <= s ^. winWidth && 0 <= y && y <= s ^. winHeight

updateBoid :: (PrimMonad m) => Float -> Gen (PrimState m) -> SimConfig -> Boid -> m Boid
updateBoid dt g cfg b = do
    nSp <- nSpFoo <$> uniformR (-(pi / 3), pi / 3) g
    let rB =
            b
                & pos
                %~ (PA.+ dt `mulSV` nSp)
                & speed
                .~ nSp
    let (fx, fy) = fixSpeed (rB ^. pos)
    return $ rB & pos %~ bimap (clamp w) (clamp h) & speed %~ bimap (fx *) (fy *)
  where
    (w, h) = cfg ^. winDims
    fixSpeed :: (Float, Float) -> (Float, Float)
    fixSpeed = bimap (foo w) (foo h)
    foo m = ((-1) ^) . fixBool . bounded m
    fixBool True = 1
    fixBool False = 0
    bounded m el = el < 0 || el > m
    clamp a el = min a $ max 0 el
    nSpFoo = flip rotateV (b ^. speed) . (* dt)

renderBoid :: SimConfig -> Boid -> Picture
renderBoid cfg b = translate (-(w / 2)) (-(h / 2)) $ color green $ polygon points
  where
    bPos = b ^. pos
    theta = b ^. speed & argV
    (w, h) = cfg ^. winDims
    points =
        [ mulSV 2 $ unitVectorAtAngle theta
        , unitVectorAtAngle $ theta + pi * 2 / 3 -- 120 deg
        , unitVectorAtAngle $ theta - (pi * 2 / 3) -- -120deg
        ]
            & map ((bPos PA.+) . mulSV 5)
