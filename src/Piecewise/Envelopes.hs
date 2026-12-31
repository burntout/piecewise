module Piecewise.Envelopes where

-- | How the volume changes over a note: rise from silence to the level, hold
-- it, then fall back to silence. Times are in seconds.
data Envelope = Envelope { name :: String, attack :: Double, hold :: Double, release :: Double, level :: Double }
instance Show Envelope where
    show e = show (name e)
instance (Eq) Envelope where
    (==) e0 e1 = name e0 == name e1

-- | Volume at time @t@ of a note lasting @d@ seconds. If the envelope is too
-- long for the note, the hold is cut short first, and then the attack and
-- release are shortened in proportion, so it always ends with the note. If it
-- is too short, the rest of the note is silent.
volumeAt :: Envelope -> Double -> Double -> Double
volumeAt e d = volume
    where
        ramps = attack e + release e
        fit = if ramps > d then d / ramps else 1
        a = fit * attack e
        r = fit * release e
        h = max 0 $ min (hold e) (d - a - r)
        volume t
            | t < a         = level e * t / a
            | t < a + h     = level e
            | t < a + h + r = level e * (a + h + r - t) / r
            | otherwise     = 0

-- | Hold until just before the end of the note, however long that is.
sustained :: Envelope -> Envelope
sustained e = e { name = name e ++ " sustained", hold = 1/0 }

-- Some constant scalings
constEnv name m = Envelope { name = name, attack = 0, hold = 1/0, release = 0, level = m }

constEnv0 = constEnv "constEnv0" 0.0
constEnv1 = constEnv "constEnv1" 1.0
constEnv2 = constEnv "constEnv2" 0.5
constEnv3 = constEnv "constEnv3" 0.3
constEnv4 = constEnv "constEnv4" 0.3

-- Some envelopes
bwap1 name m  = Envelope { name = name, attack = 0.091, hold = 0.023, release = 0.091, level = m }
bwap2 name m  = Envelope { name = name, attack = 0.050, hold = 0.011, release = 0.045, level = m }
bwap3 name m  = Envelope { name = name, attack = 0.002, hold = 0.068, release = 0.045, level = m }
short1 name m = Envelope { name = name, attack = 0.023, hold = 0,     release = 0.023, level = m }

bwap1Env = bwap1 "bwap1Env" 1.0
bwap2Env = bwap2 "bwap2Env" 1.0
bwap3Env = bwap3 "bwap3Env" 1.0
short1Env = short1 "short1Env" 1.0

bwap1Env2 = bwap1 "bwap1Env2" 0.5
bwap2Env2 = bwap2 "bwap2Env2" 0.5
bwap3Env2 = bwap3 "bwap3Env2" 0.5
short1Env2 = short1 "short1Env2" 0.5

bwap1Env3 = bwap1 "bwap1Env3" 0.3
bwap2Env3 = bwap2 "bwap2Env3" 0.3
bwap3Env3 = bwap3 "bwap3Env3" 0.3
short1Env3 = short1 "short1Env3" 0.3
