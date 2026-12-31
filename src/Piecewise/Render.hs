-- | Turning music into samples and WAV files.
module Piecewise.Render where

import qualified Data.ByteString.Builder as BB
import Data.Int (Int32)
import qualified Data.Vector.Unboxed as V
import Piecewise.Envelopes
import Piecewise.Music
import Piecewise.Notes
import Piecewise.VoiceWaves
import Piecewise.Voices
import System.IO

noteToSamples :: Note -> Samples
noteToSamples n = V.imap (\i x -> x * volume (seconds i)) wave
    where
        wave = waveGen (voice n) (pitch n) (duration n)
        volume = volumeAt (envelope n) (duration n)
        seconds i = fromIntegral i / fromIntegral sampleRate

musicToSamples :: Music Note -> Samples
musicToSamples (Prim n)    = noteToSamples n
musicToSamples (With e m)  = applyEffect e (musicToSamples m)
musicToSamples m@(_ :+: _) = V.concat $ map musicToSamples (passages m)
    where
        passages (a :+: b) = passages a ++ passages b
        passages a         = [a]
musicToSamples m@(_ :=: _) = mix $ map musicToSamples (layers m)
    where
        layers (a :=: b) = layers a ++ layers b
        layers a         = [a]

applyEffect :: Effect -> Samples -> Samples
applyEffect Normalize xs      = normalize xs
applyEffect (HardFlange n) xs = normalize $ V.imap (\i x -> if i < n then x else x + xs V.! (i - n)) xs
applyEffect (FadeIn n) xs     = V.imap (\i x -> if i < n then x * (fromIntegral i / fromIntegral n) else x) xs
applyEffect Reverse xs        = V.reverse xs

-- | Full scale is -1 to 1. Anything beyond that is clipped.
toInt32 :: Double -> Int32
toInt32 x
    | x >= 0    = truncate $ min 1 x * fromIntegral (maxBound :: Int32)
    | otherwise = truncate $ negate (max (-1) x) * fromIntegral (minBound :: Int32)

-- | Samples as 32 bit integers, with no header
pcm :: Samples -> BB.Builder
pcm = V.foldr (\x rest' -> BB.int32LE (toInt32 x) <> rest') mempty

-- | A mono WAV file: a 44 byte header, then the samples as 32 bit integers.
wavFile :: Samples -> BB.Builder
wavFile xs = mconcat
    [ BB.string7 "RIFF", word32 (36 + dataSize), BB.string7 "WAVE"
    , BB.string7 "fmt ", word32 16
    , word16 1                              -- integer samples
    , word16 1                              -- one channel
    , word32 sampleRate
    , word32 (sampleRate * frameSize)       -- bytes per second
    , word16 frameSize
    , word16 bitrate
    , BB.string7 "data", word32 dataSize
    , pcm xs
    ]
    where
        frameSize = bitrate `div` 8
        dataSize = V.length xs * frameSize
        word16 = BB.word16LE . fromIntegral
        word32 = BB.word32LE . fromIntegral

-- | Render to a WAV file.
writeMusic :: FilePath -> Music Note -> IO ()
writeMusic path m = withBinaryFile path WriteMode $ \h ->
    BB.hPutBuilder h $ wavFile $ musicToSamples m
