{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Config where

import Control.Monad.Primitive
import Control.Monad.Random
import Data.Aeson
import GHC.Generics
import Graphics.Gloss.Data.Vector (mulSV, unitVectorAtAngle)
import Lens.Micro
import Lens.Micro.TH
import System.Random.MWC


data SimConfig = SimConfig
    { _numBoids :: Int
    , _maxSpeed :: Float
    , _winHeight :: Float
    , _winWidth :: Float
    }
    deriving (Show, Generic)

instance FromJSON SimConfig where
    parseJSON = withObject "SimfConfig" $ \v ->
        SimConfig
            <$> v .:? "_numBoids" .!= 100
            <*> v .:? "_maxSpeed" .!= 55
            <*> v .:? "_winHeight" .!= 600.0
            <*> v .:? "_winWidth" .!= 800.0

makeLenses ''SimConfig

winDims = Lens.Micro.to $ \r -> (r ^. winWidth, r ^. winHeight)


