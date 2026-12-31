module Piecewise.VoiceWaves where
import System.Random
import Piecewise.Pitches


-- type Effect = WaveCycle -> WaveCycle
type VoiceWave = Double -> Double -> [Double]

sampleRate = 44100::Int
bitrate = 32::Int

-- Number of samples in d seconds
sampleCount :: Double -> Int
sampleCount d = round (d * fromIntegral sampleRate)

-- Play one cycle of each function in turn, over and over. The functions take
-- an angle from 0 to 2 * pi. The position in the cycle is worked out afresh for
-- every sample, so a cycle need not be a whole number of samples and the pitch
-- is exact.
genWaveForm :: [Double -> Double] -> VoiceWave
genWaveForm fs p d = map sample [0 .. sampleCount d - 1]
    where
        sample i = (fs !! (cycleNo `mod` length fs)) (2 * pi * (t - fromIntegral cycleNo))
            where
                t = fromIntegral i * p / fromIntegral sampleRate
                cycleNo = floor t :: Int

-- silence / rest
genSilenceWave :: VoiceWave
genSilenceWave = genWaveForm [\x -> 0]

-- Some sineWave related voices
genSineWave :: VoiceWave
genSineWave = genWaveForm [\x -> 0.25 * sin(x)]

genOrganWave :: VoiceWave
genOrganWave = genWaveForm [\x -> 0.5 * (sin(x) + 0.5 * sin(2*x) + 0.25 * sin(4*x) + 0.125 * sin(8*x))]

wobbleFuncs = map (\x y -> 0.5 * sin (x * y) ) [1.0, 1.1 .. 3]
genWobbleWave :: VoiceWave 
genWobbleWave = genWaveForm (wobbleFuncs ++ (reverse wobbleFuncs))

-- Some generalised square waves, with variable pulse width

squareFunc pw x 
    | x < 2 * pw * pi  = -0.3
    | x >= 2 * pw * pi = 0.3

sqfs = map ( squareFunc ) [0.10, 0.11 .. 0.90]

genPWSquareWave :: VoiceWave
genPWSquareWave = genWaveForm sqfs

genSquareWave :: VoiceWave
genSquareWave = genWaveForm [squareFunc 0.4]

-- Some generalised saw tooth waves
--
saw1 x = -0.5 + x/(2 * pi)

saw2 d x
    | x < d                         = -0.5 * x / d
    | (x >=d) && (x < (2 * pi - d)) = (x - pi) / (2 * (pi -d))
    | x >= 2 * pi - d               = (-0.5 * x + pi) / d

saws = map saw2 $ [0.1, 0.2 .. 1.5] ++ (reverse [0.1, 0.2 .. 1.5])

genSaw1Wave :: VoiceWave
genSaw1Wave = genWaveForm [saw1]

genSaw2Wave :: VoiceWave
genSaw2Wave = genWaveForm [saw2 (pi/2)]

genSaw3Wave :: VoiceWave
genSaw3Wave = genWaveForm saws


-- Some attempts to generate bursts of white noise.
--

whiteNoise :: Int -> [Double]
whiteNoise n = take n $ randomRs (-0.5, 0.5) $ mkStdGen 42

-- Play a burst of noise over and over, passing it through a filter between
-- repeats. The period is in samples and need not be whole: repeats are cut to
-- the whole number of samples either side of it, so that they average out to it.
genLoopedNoise :: ([Double] -> [Double]) -> Double -> Double -> [Double]
genLoopedNoise next period d = take (sampleCount d) $ concat $ zipWith take lengths repeats
    where
        repeats = iterate next $ whiteNoise (ceiling period)
        starts = map (\k -> ceiling (k * period)) [0 ..]
        lengths = zipWith (-) (tail starts) starts

-- Period of a pitch, in samples
period :: Pitch -> Double
period p = fromIntegral sampleRate / p

genMetalNoise :: VoiceWave
genMetalNoise p = genLoopedNoise id (period p)

genWhiteNoise d = whiteNoise (sampleCount d)

-- Simple Karplus Strong Algorithm
-- http://crypto.stanford.edu/~blynn/sound/karplusstrong.html
-- Averaging neighbouring samples delays each repeat by half a sample, so the
-- loop is made shorter by that much to keep it in tune.
ks xs = map (* 0.5) $ zipWith (+) xs (0:xs)
genPluckWave :: VoiceWave
genPluckWave p = genLoopedNoise ks (period p - 0.5)


-- Attempt to generate a tuned snare drum using a Karplus Strong technique
ksd xs = map (* 0.5) $ zipWith f xs (0:xs)
    where 
        f x y 
             | x >= y    = (x + y)
             | otherwise = 0
             -- | otherwise = -(x + y)

-- This filter delays each repeat by about one sample (measured, not derived)
genSn :: VoiceWave
genSn p = genLoopedNoise ksd (period p - 1)

-- Normalize volumes
-- normalize :: Effect 
normalize xs = map (*scale) xs
   where
        scale = 0.5 / (maximum xs)

-- Simple Diode Distortion Filter
diodeFilter d xs = normalize $ diodeFilter' d xs
diodeFilter' _ [] = []
diodeFilter' d (w:ws)
    | (abs w) < d  = w:(diodeFilter' d ws)
    | otherwise    = ((signum  w) * d) : (diodeFilter' d ws)


-- Apply some distortion effects to waves
genDistSaw :: VoiceWave
genDistSaw p d  = diodeFilter 0.3 $ genSaw2Wave p d
genDistOrgan :: VoiceWave
genDistOrgan p d  = diodeFilter 0.20 $ genOrganWave p d
genDistSn p d = diodeFilter 0.20 $ genSn p d

-- Mixing waves ? 
mix wave1 wave2 
    | (length wave1) >= (length wave2) = zipWith (+) wave1 $ concat $ repeat wave2
    | otherwise                        = mix wave2 wave1

-- Generate Chords (it's like the dual of building arpeggios ? )
chord wave ps d = foldr mix [0] $ map (\p -> wave p d) ps 

-- generate some minor chord stab VoiceWaves
genMinorSquare :: VoiceWave
genMinorSquare p d  = chord genSquareWave ((map transpose [0, 3, 7]) <*> [p]) d
genMinorSaw2 :: VoiceWave
genMinorSaw2 p d  = chord genSaw2Wave ((map transpose [0, 3, 7]) <*> [p]) d
