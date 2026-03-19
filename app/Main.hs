{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Boid
import Config
import Data.Aeson (eitherDecode)
import Data.Bifunctor (Bifunctor (bimap))
import Data.ByteString.Char8 (hPutStrLn)
import Data.ByteString.Lazy qualified as B
import Data.Tuple (swap)
import GHC.IO.Handle.FD (stderr)
import Graphics.Gloss
import Graphics.Gloss.Data.Vector (unitVectorAtAngle)
import Graphics.Gloss.Interface.IO.Simulate (simulateIO)
import Lens.Micro
import StateMgm
import Text.Printf (hPrintf)

disp :: SimConfig -> Display
disp cfg = InWindow "Neat Evo Hask" (cfg ^. winDims & bimap floor floor) (100, 100)

loadConfig :: FilePath -> IO (Either String SimConfig)
loadConfig path = eitherDecode <$> B.readFile path

render :: AppState -> IO Picture
render st = st ^. boids & pictures . map (renderBoid $ st ^. sysCfg) & pure

main :: IO ()
main =
    loadConfig "./sim-config.json" >>= \case
        Left err -> hPrintf stderr $ "Config error: " ++ err
        Right cfg -> do
            appST <- initAppState cfg
            simulateIO (disp cfg) black 60 appST render (const stepAppST)
