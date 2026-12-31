module Main where

import Control.Monad (unless)
import Piecewise
import Piecewise.VoiceWaves
import System.Exit

-- A voice whose samples all equal the pitch, lasting `duration` samples, so
-- that rendered music can be written out by hand.
flat :: Voice
flat = Voice { voiceName = "flat", waveGen = \p d -> replicate (round d) p }

n :: Double -> Double -> Music Note
n p d = Prim $ setVoice flat $ setDuration d $ setEnvelope constEnv1 $ note p

a, b, c :: Music Note
a = n 1 1 :+: n 2 1
b = n 10 3
c = n 100 6

-- Pitch of a voice, from the time between its first and last upward crossings
-- of zero
heardPitch :: VoiceWave -> Double -> Double
heardPitch wave p = fromIntegral (length ups - 1) * 44100 / fromIntegral (last ups - head ups)
    where
        ws = wave p 5
        ups = [i | (i, x, y) <- zip3 [0 :: Int ..] ws (tail ws), x < 0, y >= 0]

near :: Double -> Double -> Double -> Bool
near tolerance x y = abs (x - y) <= tolerance

-- Attack 1, hold 2, release 1, at half volume
hump :: Envelope
hump = Envelope { name = "hump", attack = 1, hold = 2, release = 1, level = 0.5 }

checks :: [(String, Bool)]
checks =
    [ ("sequence",                musicToDoubles (a :+: b) == [1, 2, 10, 10, 10])
    , ("shorter layer loops",     musicToDoubles (a :=: b) == [11, 12, 11])
    , ("layering is commutative", musicToDoubles (a :=: b) == musicToDoubles (b :=: a))
    , ("layering is associative", musicToDoubles ((a :=: b) :=: c) == musicToDoubles (a :=: (b :=: c)))
    , ("all layers loop to the longest", musicToDoubles ((a :=: b) :=: c) == [111, 112, 111, 112, 111, 112])
    , ("operator precedence",     (a :+: b :=: c :+: a) == ((a :+: b) :=: (c :+: a)))
    , ("stack normalizes",        musicToDoubles (stack [a, n 2 2]) == [0.375, 0.5])
    , ("flange",                  musicToDoubles (hardFlange 1 a) == [1/6, 0.5])
    , ("fade in",                 musicToDoubles (fadeIn 2 (n 4 4)) == [0, 2, 4, 4])
    , ("backwards",               musicToDoubles (backwards a :+: a) == [2, 1, 1, 2])
    , ("transpose reaches every layer and effect",
        musicToDoubles (noteTranspose 12 <$> backwards (a :=: b)) == [22, 24, 22])
    , ("applicative order matches lists",
        (line [(+ 1), (* 2)] <*> line [10, 20]) == chain [line [11, 21], line [20, 40 :: Int]])
    , ("cycling",                 cycling [(+ 1), (* 2)] (line [10, 20, 30]) == line [11, 40, 31 :: Int])
    , ("setters replace",         duration (setDuration 2 $ setDuration 1 $ note 1) == 2)
    , ("oscillators are in tune", and [near 0.1 p (heardPitch w p) | w <- [genSineWave, genSquareWave, genSaw1Wave], p <- [55, 440, 1760]])
    , ("envelope with room to spare", map (volumeAt hump 6) [0, 0.5, 1, 2.9, 3.5, 4, 5] == [0, 0.25, 0.5, 0.5, 0.25, 0, 0])
    , ("envelope loses its hold first", map (volumeAt hump 2) [0, 0.5, 1, 1.5, 2] == [0, 0.25, 0.5, 0.25, 0])
    , ("envelope ramps shrink to fit", map (volumeAt hump 1) [0, 0.25, 0.5, 0.75, 1] == [0, 0.25, 0.5, 0.25, 0])
    , ("sustained envelope fills the note", map (volumeAt (sustained hump) 9) [0.5, 7.9, 8.5, 9] == [0.25, 0.5, 0.25, 0])
    ]

main :: IO ()
main = do
    let failed = [name | (name, ok) <- checks, not ok]
    mapM_ (putStrLn . ("FAILED: " ++)) failed
    unless (null failed) exitFailure
    putStrLn $ show (length checks) ++ " checks passed"
