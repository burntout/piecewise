# Piecewise

A toy functional music synthesis and composition tool, written in Haskell.

A tune is a Haskell value. Every sound is computed from mathematical functions,
with no samples or audio libraries, and the result is written to a WAV file or
played live from GHCi.

```haskell
import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P

bass  = setVoice saw3Wave . setDuration D.n4 . setEnvelope bwap1Env . note <$> line [P.a1, P.e1]
drums = setVoice distSn . setDuration D.n8 . setEnvelope constEnv2 . note <$> line [P.a4, P.a2]

verse  = stack [times 4 bass, drums]          -- together; drums loop to fit
tune   = verse :+: hardFlange 1000 verse      -- one after the other
higher = noteTranspose 5 <$> tune             -- transposes every layer

main = writeMusic "out.wav" higher
```

## Documentation

- [Tutorial](docs/tutorial.md): write a tune from nothing, one part at a time.
- [Reference](docs/reference.md): every operator, voice, envelope, duration and
  effect, and how to add your own.
- [Playing live](docs/live.md): change a tune in GHCi while it plays.

## Getting started

You need GHC 8.10 or later and `cabal`. It has been tested only with GHC 9.4.7
on Linux. Playing sound directly also needs `aplay`, from the `alsa-utils`
package; without it you can still write WAV files.

    cabal update
    cabal run tune1

This writes `out.wav` to the current directory. The other programs are:

| Command | What it does |
|---|---|
| `cabal run tune2` | writes `out.wav`, then plays it with `aplay` |
| `cabal run patterns` | the same, for the earliest sketches |
| `cabal run patterns -- stab` | a sketch by name; an unknown name lists them all |
| `cabal repl tune2` | opens GHCi, ready to [play live](docs/live.md) |
| `cabal test` | checks the `Music` type and its rendering |

### If `cabal update` fails

`cabal` 3.8.1, the version in Ubuntu 24.04, has been seen to stop with
`root.json does not have enough signatures`. On Debian and Ubuntu you can avoid
Hackage by using the packaged libraries:

    sudo apt install ghc cabal-install libghc-random-dev libghc-vector-dev
    mkdir -p ~/.cabal-local/packages
    cat > ~/.cabal-local/config <<END
    repository local
      url: file+noindex://$HOME/.cabal-local/packages
    END
    export CABAL_CONFIG=~/.cabal-local/config
    cabal run --offline tune1

`CABAL_CONFIG` applies to the current shell only. Add `--offline` to the other
commands too.

## Layout

- `src/` is the library. `Piecewise` re-exports what a tune needs, except pitch
  and duration names, which are imported qualified.
- `tunes/` has one program per tune.
- `test/` has the checks run by `cabal test`.
- `cbits/` holds the few lines of C that let live playing survive `:reload`.
