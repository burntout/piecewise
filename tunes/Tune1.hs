module Main where

import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P

-- Bass
notes1 = line (map noteTranspose [0, 0, 10]) <*> line (map note [P.a1, P.e1])
durMap1 = map setDuration [D.n4d, D.n4d, D.n4]

d1 = cycling durMap1 notes1
v1 = setVoice saw3Wave <$> d1
p1 = times 8 $ setEnvelope bwap1Env <$> v1

-- Drums
notes2 = line $ map note [P.a4, P.a3, P.a2, P.a1, P.a2, P.a3, P.a4]
durMap2 = map setDuration [D.n16, D.n16, D.n8, D.n16, D.n16, D.n16, D.n16]
e2 = map setEnvelope [constEnv2, constEnv3, constEnv2]

d2 = cycling durMap2 notes2
v2 = setVoice distSn <$> d2
p2 = times 8 $ cycling e2 v2
p4 = times 2 p2

-- Stabs
stabVoices = line $ map setVoice $ replicate 2 silence ++ replicate 4 minorSquareStab ++ replicate 2 silence
stabEnvs = map setEnvelope [bwap2Env3, short1Env3, constEnv0]

notes3 = line (map noteTranspose [0, 0, 0, 5, 5, 5, -2, -3, -4, 0, 0, 0]) <*> line [note P.a4]
durMap3 = map setDuration [D.n16, D.n16, D.n8]

d3 = cycling durMap3 notes3
v3 = stabVoices <*> d3
p3 = cycling stabEnvs v3

-- Triplet stabs
d4 = line [setDuration D.n8t $ note P.a3]
v4 = stabVoices <*> d4
p5 = cycling stabEnvs v4

tune :: Music Note
tune = chain
    [ stack [p1, p4]
    , stack [p1, p4, p1, p3]
    , hardFlange 1000 $ stack [p1, p4]
    , stack [p1, p2, p5]
    , hardFlange 750 $ stack [p5, p2]
    , hardFlange 750 $ stack [p3, p2]
    , hardFlange 500 p2
    ]

main :: IO ()
main = writeMusic "out.wav" tune
