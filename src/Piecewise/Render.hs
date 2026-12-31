-- | Turning music into samples and WAV files.
module Piecewise.Render where

import Data.WAVE
import Piecewise.Envelopes
import Piecewise.Music
import Piecewise.Notes
import Piecewise.VoiceWaves
import Piecewise.Voices

-- | Nothing if any of the note's fields is missing.
noteToDoubles :: Note -> Maybe [Double]
noteToDoubles n = do
    d <- duration n
    p <- pitch n
    v <- voice n
    e <- envelope n
    return $ applyEnvelope (envl e) (waveGen v p d)

-- | Nothing if any note is incomplete.
musicToDoubles :: Music Note -> Maybe [Double]
musicToDoubles (Prim n)    = noteToDoubles n
musicToDoubles (With e m)  = applyEffect e <$> musicToDoubles m
musicToDoubles m@(_ :+: _) = concat <$> traverse musicToDoubles (passages m)
    where
        passages (a :+: b) = passages a ++ passages b
        passages a         = [a]
musicToDoubles m@(_ :=: _) = mixLooped <$> traverse musicToDoubles (layers m)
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

-- | Render to a WAV file. Fails if any note is incomplete.
writeMusic :: FilePath -> Music Note -> IO ()
writeMusic path m = case musicToDoubles m of
    Just ds -> putWAVEFile path $ genWaveFile ds
    Nothing -> ioError $ userError
        "cannot render: a note is missing its pitch, voice, duration or envelope"
