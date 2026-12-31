# Writing a tune

This builds a short tune from an empty file. It assumes that you know some
Haskell and that `cabal run tune1` works (see the [README](../README.md)).

## 1. Make a program

Each tune is its own program. Create `tunes/MyTune.hs`:

```haskell
module Main where

import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P

bass = setVoice saw3Wave . setDuration D.n4 . setEnvelope bwap1Env . note
    <$> line [P.a1, P.a1, P.a2, P.g1, P.g1, P.e1]

tune :: Music Note
tune = bass

main :: IO ()
main = writeMusic "mytune.wav" tune
```

and add it to `piecewise.cabal`:

```cabal
executable mytune
    import:           tune
    main-is:          MyTune.hs
```

Now `cabal run mytune` writes `mytune.wav`: six bass notes, all the same length.
The steps below each replace part of this file.

## 2. What a note is

Read the definition of `bass` from the right:

- `line [P.a1, ...]` puts the pitches in sequence. Its type is `Music Pitch`.
- `<$>` applies a function to everything in the sequence.
- `note` turns a pitch into a note that has nothing but a pitch.
- `setEnvelope`, `setDuration` and `setVoice` fill in the rest: how the volume
  changes, how long it lasts, and what it sounds like.

The result is a `Music Note`. A `Note` always has all three. If you leave one
out, the tune does not compile, and the error mentions `Unset`:

    Couldn't match type `Unset' with `Voice'

Keep the signature `tune :: Music Note`, so that this error appears there and
not somewhere further away.

## 3. Add a rhythm

`cycling` takes a list of functions and applies them to successive notes,
starting again when it runs out. Give it durations, and it is a rhythm:

```haskell
bassLine = line $ map note [P.a1, P.a1, P.a2, P.g1, P.g1, P.e1]
bassRhythm = map setDuration [D.n8d, D.n8d, D.n8]

bass = setVoice saw3Wave . setEnvelope bwap1Env <$> cycling bassRhythm bassLine
```

`D.n8` is an eighth note and `D.n8d` a dotted one, so the three durations make
two beats, and the six notes make one bar of four beats.

The melody and rhythm are separate values, and their lengths need not match.
Three durations over a seven-note melody would shift the rhythm against the
melody on every repeat.

## 4. Add drums and stabs

The same function works for voices and envelopes. The noise voices, such as `sn`
and `distSn`, serve as drums, and lower pitches sound deeper:

```haskell
drums = setDuration D.n4 . setEnvelope constEnv2
    <$> cycling (map setVoice [distSn, sn]) (line $ map note [P.a1, P.a4, P.a1, P.a3])
```

For rests, cycle through a list that includes the voice `silence`. This plays a
minor chord on every off-beat:

```haskell
stabs = setDuration D.n8 . setEnvelope bwap2Env3
    <$> cycling (map setVoice [silence, minorSawStab]) (line $ replicate 8 $ note P.a3)
```

## 5. Put the parts together

There are two ways to combine passages, `:+:` in sequence and `:=:` together.
`chain` and `stack` do the same for lists, and `times` repeats:

```haskell
groove = stack [bass, drums, stabs]

tune :: Music Note
tune = chain
    [ times 2 bass
    , times 2 $ stack [bass, drums]
    , times 4 groove
    ]
```

`stack` also evens out the volume of the mix. Layers need not be the same length:
the shorter ones loop until the longest ends.

## 6. Vary it

Because a tune is an ordinary value, you can transform a whole passage at once.
Extend the arrangement:

```haskell
tune :: Music Note
tune = chain
    [ times 2 bass
    , times 2 $ stack [bass, drums]
    , times 4 groove
    , times 2 $ noteTranspose 5 <$> groove    -- every layer, five semitones up
    , hardFlange 1000 $ times 2 groove        -- an effect on the whole mix
    , line [noteTranspose 0, noteTranspose 7, noteTranspose 5, noteTranspose 0] <*> bass
    ]
```

The last line plays `bass` once for each function in the list, so a sequence of
transpositions becomes a progression.

Note that `<$>` binds tighter than `:+:` and `:=:`. To transpose both halves of
`a :+: b`, write `noteTranspose 5 <$> (a :+: b)`.

## Next

- Run `cabal repl mytune` and type `live 1 tune` to hear changes as you make
  them. See [Playing live](live.md).
- The [reference](reference.md) lists all the voices, envelopes and effects.
- `tunes/Tune1.hs` and `tunes/Tune2.hs` are longer examples in the same style.
