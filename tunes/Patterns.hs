-- | The earliest sketches. Run with the name of a sketch to render it, or with
-- no name for riley.
module Main where

import Piecewise
import Piecewise.Pitches
import Piecewise.VoiceWaves (genWobbleWave)
import System.Environment
import System.Exit
import System.Process

-- Make a finished note from a pitch
play :: Voice -> Double -> Envelope -> Pitch -> Note
play v d e = setVoice v . setDuration d . setEnvelope e . note

shifts :: [Double] -> Music (Pitch -> Pitch)
shifts = line . map transpose

-- Voices.wobbleWave plays a sine wave, so the wobble needs its own voice here
wobble = Voice { voiceName = "wobble", waveGen = genWobbleWave }

riffArp root = shifts [0, 5, 7, 10, 0, 5, 7, 12] <*> line [root]
riff0 = times 4 $ play wobble 0.25 bwap1Env <$> riffArp a3
riff1 = times 4 $ play wobble 0.125 bwap1Env <$> riffArp a3
riff2 = times 4 $ play squareWave 0.125 bwap1Env <$> riffArp a2
riff3 = times 4 $ play squareWave 0.125 short1Env <$> riffArp a2
riff4 = times 4 $ play squareWave 0.125 short1Env <$> riffArp a1

riff = chain [riff0, riff0, riff1, riff2, riff3, riff4, riff4]

arp1arp = shifts [0, 5, 7, -5, 0, 5, 7, -2]
arp0 = arp1arp <*> line [a1, a1, a2, a2]
arp1 = arp1arp <*> arp0
arp2 = transpose (-12) <$> arp0
arp3 = transpose (-24) <$> arp0

parp = shifts [0, 12, 3, 15, 5, 17, -2, 10]
parp0 = parp <*> line [a2]
parp1 = parp <*> parp0

pmessVoices = line [play distSaw 0.125 bwap3Env, play distOrgan 0.125 bwap3Env]
pmess0 = pmessVoices <*> parp0
pmess1 = pmessVoices <*> parp1
pmess2 = pmessVoices <*> (transpose (-12) <$> parp0)

pmess = chain [pmess0, pmess0, pmess1, pmess0, pmess2]

stabArp = shifts [12, 12, 12, 0, 5, 5, 7, -2] <*> line [a3]
stabShort = shifts [12, 12, 12, 0] <*> line [a3]
stab0 = play minorSawStab 0.125 bwap2Env <$> stabArp
stab1 = play minorSquareStab 0.125 bwap2Env <$> stabArp
stab2 = play minorSawStab 0.25 bwap1Env <$> stabShort
stab3 = times 2 $ play minorSawStab 0.125 bwap1Env <$> stabShort

stab = chain [stab0, stab1, stab2, stab3]

rileyScale = shifts [0, 2, 4, 5, 7, 9, 11, 12]
rileyRoots = [[a1, a2], [a2, a3], [a3, d4], [a4, d5, e5, a5], [a5, d4]]
rileyUp = concat [foldr (:) [] (rileyScale <*> line roots) | roots <- rileyRoots]

riley = play saw3Wave 0.125 constEnv1 <$> line (rileyUp ++ reverse rileyUp)

tones0 = play squareWave 0.125 constEnv1 <$> arp0
tones1 = play squarePWWave 0.125 constEnv1 <$> arp1
tones2 = setEnvelope bwap2Env <$> tones1
tones3 = setEnvelope bwap2Env <$> tones0

arptonesUp = fadeIn 200000 $ chain [tones0, tones0, tones1, tones2, tones2, tones3, tones3]
arptones = arptonesUp :+: backwards arptonesUp

-- A short pattern, a long one, and the short one again
sandwich n = chain [n <$> arp0, n <$> arp1, n <$> arp0]
ptones = sandwich $ play pluckWave 0.125 constEnv1
stones = sandwich $ play saw3Wave 0.125 constEnv1
dotones = chain [dotones0, play distOrgan 0.125 bwap3Env <$> arp1, dotones0]
    where dotones0 = play distSaw 0.125 bwap3Env <$> arp0

mnoise0 = play metalWave 0.125 bwap2Env <$> chain [arp0, arp2, arp3]
mnoise1 = play metalWave 0.125 constEnv1 <$> chain [arp0, arp2]

mnoise = chain [mnoise0, mnoise1, mnoise0]

snares = line $ map (play sn 1 constEnv1) [20, 30, 40, 50, 60, 70]

sketches :: [(String, Music Note)]
sketches =
    [ ("riley", riley), ("riff", riff), ("pmess", pmess), ("stab", stab)
    , ("arptones", arptones), ("mnoise", mnoise), ("ptones", ptones)
    , ("stones", stones), ("dotones", dotones), ("snares", snares)
    ]

main :: IO ()
main = do
    args <- getArgs
    case args of
        []                                     -> render riley
        [name] | Just m <- lookup name sketches -> render m
        _ -> die $ "usage: patterns [" ++ unwords (map fst sketches) ++ "]"
    where
        render m = do
            writeMusic "out.wav" m
            _ <- runCommand "aplay -q out.wav"
            return ()
