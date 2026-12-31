module Main where

import Control.Monad (unless)
import Piecewise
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

checks :: [(String, Bool)]
checks =
    [ ("sequence",                musicToDoubles (a :+: b) == Just [1, 2, 10, 10, 10])
    , ("shorter layer loops",     musicToDoubles (a :=: b) == Just [11, 12, 11])
    , ("layering is commutative", musicToDoubles (a :=: b) == musicToDoubles (b :=: a))
    , ("layering is associative", musicToDoubles ((a :=: b) :=: c) == musicToDoubles (a :=: (b :=: c)))
    , ("all layers loop to the longest", musicToDoubles ((a :=: b) :=: c) == Just [111, 112, 111, 112, 111, 112])
    , ("operator precedence",     (a :+: b :=: c :+: a) == ((a :+: b) :=: (c :+: a)))
    , ("stack normalizes",        musicToDoubles (stack [a, n 2 2]) == Just [0.375, 0.5])
    , ("flange",                  musicToDoubles (hardFlange 1 a) == Just [1/6, 0.5])
    , ("fade in",                 musicToDoubles (fadeIn 2 (n 4 4)) == Just [0, 2, 4, 4])
    , ("backwards",               musicToDoubles (backwards a :+: a) == Just [2, 1, 1, 2])
    , ("transpose reaches every layer and effect",
        musicToDoubles (noteTranspose 12 <$> backwards (a :=: b)) == Just [22, 24, 22])
    , ("applicative order matches lists",
        (line [(+ 1), (* 2)] <*> line [10, 20]) == chain [line [11, 21], line [20, 40 :: Int]])
    , ("cycling",                 cycling [(+ 1), (* 2)] (line [10, 20, 30]) == line [11, 40, 31 :: Int])
    , ("incomplete note",         musicToDoubles (a :+: Prim (note 1)) == Nothing)
    ]

main :: IO ()
main = do
    let failed = [name | (name, ok) <- checks, not ok]
    mapM_ (putStrLn . ("FAILED: " ++)) failed
    unless (null failed) exitFailure
    putStrLn $ show (length checks) ++ " checks passed"
