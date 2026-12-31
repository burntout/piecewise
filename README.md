# Toy functional music synthesis and composition tool

## Running

Needs GHC and `cabal`. Each program writes `out.wav` to the current directory;
`tune2` and `patterns` then play it with `aplay`.

    cabal update
    cabal run tune1
    cabal run tune2
    cabal run patterns          # or: cabal run patterns -- stab
    cabal test

## Layout

- `src/` is the library. `Piecewise` re-exports what a tune needs, except pitch
  and duration names, which are imported qualified.
- `tunes/` has one program per tune.
- `test/` checks the `Music` type and its rendering.

## Writing music

A tune is a `Music Note`: a tree of notes joined by `:+:` (in sequence) and
`:=:` (together, with shorter parts looping to fit the longest).

```haskell
import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P

bass  = setVoice saw3Wave . setDuration D.n4 . setEnvelope bwap1Env . note <$> line [P.a1, P.e1]
drums = setVoice distSn . setDuration D.n8 . setEnvelope constEnv2 . note <$> line [P.a4, P.a2]

verse = stack [times 4 bass, drums]           -- layer, then normalize the volume
tune  = verse :+: hardFlange 1000 verse
higher = noteTranspose 5 <$> tune             -- transposes every layer

main = writeMusic "out.wav" higher
```

- `line` makes a sequence from a list of notes; `chain` and `stack` join passages.
- `cycling fs m` applies each function in turn to successive notes, which is how
  rhythms, voices and envelopes are laid over a melody.
- A note starts as a bare pitch, `note P.a1`. It needs a voice, a duration and an
  envelope before it can be rendered, and leaving one out is a type error that
  mentions `Unset`.
- Envelopes are in seconds, and one that is too long for its note is shortened to
  fit. On a longer note the rest is silent, unless you use `sustained bwap1Env`,
  which holds until the note ends.
- `line fs <*> m` plays the whole of `m` once for each function in `fs`.
