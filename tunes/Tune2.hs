module Main where

import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P
import System.Process

arp1arp = line $ map noteTranspose $ [0, 0, 7, 10, 0, 0, 0, -2] ++ [0, -2, 7, 9, 0, 0, -2, -4]
arp0 = arp1arp <*> line (map note [P.a2, P.a2, P.a3, P.a3])
arp1 = arp1arp <*> arp0

foob = times 2 $ line $ map note [P.e1, P.a4]
foobVoice = map setVoice [wobbleWave, sn]
foobEnv = map setEnvelope [bwap3Env, constEnv1]
foobDur = map setDuration [D.n4, D.n4]

fooba = times 8 $ line $ map note [P.a1, P.a4, P.a4, P.a4, P.f1, P.a2, P.a3]
foobaVoice = map setVoice [organWave, sn, sn, distSn, distSn, distSn, distSn]
foobaDur = map setDuration [D.n4, D.n16, D.n16, D.n8, D.n4, D.n8d, D.n16]

p0 = cycling foobEnv $ cycling foobDur $ cycling foobVoice foob
p1 = cycling foobEnv $ cycling foobaDur $ cycling foobaVoice fooba

voiceMap = map setVoice [saw1Wave, saw2Wave, saw3Wave, silence, squareWave, squarePWWave, silence]
envMap = map setEnvelope [bwap3Env, constEnv1, constEnv2, short1Env]
rhythmMap = map setDuration [D.n8, D.n16, D.n16, D.n8, D.n16, D.n16]

p3 = cycling envMap $ cycling rhythmMap $ cycling voiceMap arp1

-- An alternative arrangement, not currently played
outPattern = chain [p0, p0, p1, p0, p0]

-- The inner stack balances the volume of p3 before p1 is added
tune :: Music Note
tune = stack [stack [p3], p1]

main :: IO ()
main = do
    writeMusic "out.wav" tune
    _ <- runCommand "aplay -q out.wav"
    return ()
