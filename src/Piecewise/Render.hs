-- | Turning music into samples and WAV files.
module Piecewise.Render where

import Data.WAVE
import Piecewise.Envelopes
import Piecewise.Music
import Piecewise.Notes
import Piecewise.VoiceWaves
import Piecewise.Voices

noteToDoubles :: Note -> [Double]
noteToDoubles n = zipWith (*) wave $ map (volume . seconds) [0 ..]
    where
        wave = waveGen (voice n) (pitch n) (duration n)
        volume = volumeAt (envelope n) (duration n)
        seconds i = fromIntegral (i :: Int) / fromIntegral sampleRate

musicToDoubles :: Music Note -> [Double]
musicToDoubles (Prim n)    = noteToDoubles n
musicToDoubles (With e m)  = applyEffect e (musicToDoubles m)
musicToDoubles m@(_ :+: _) = concatMap musicToDoubles (passages m)
    where
        passages (a :+: b) = passages a ++ passages b
        passages a         = [a]
musicToDoubles m@(_ :=: _) = mixLooped $ map musicToDoubles (layers m)
    where
        layers (a :=: b) = layers a ++ layers b
        layers a         = [a]

-- | Add layers together, looping each one to the length of the longest.
-- Mixing all the layers at once, rather than in pairs, means the result does
-- not depend on how a chain of ':=:' is bracketed.
mixLooped :: [[Double]] -> [Double]
mixLooped layers = case filter (not . null) layers of
    []  -> []
    xss -> foldl1 (zipWith (+)) $ map (take (maximum $ map length xss) . cycle) xss

applyEffect :: Effect -> [Double] -> [Double]
applyEffect Normalize ds      = normalize ds
applyEffect (HardFlange n) ds = normalize $ zipWith (+) ds (replicate n 0 ++ ds)
applyEffect (FadeIn n) ds     = zipWith (*) ds $ map (/ fromIntegral n) [0 .. fromIntegral n] ++ repeat 1
applyEffect Reverse ds        = reverse ds

genWaveFile :: [Double] -> WAVE
genWaveFile ds = WAVE header [map doubleToSample ds]
    where
        header = WAVEHeader 1 sampleRate bitrate (Just $ length ds)

-- | Render to a WAV file.
writeMusic :: FilePath -> Music Note -> IO ()
writeMusic path = putWAVEFile path . genWaveFile . musicToDoubles
