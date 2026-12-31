# Reference

- [Imports](#imports)
- [Music](#music)
- [Notes](#notes)
- [Pitches](#pitches)
- [Durations and tempo](#durations-and-tempo)
- [Voices](#voices)
- [Envelopes](#envelopes)
- [Effects and volume](#effects-and-volume)
- [Rendering](#rendering)
- [Where things are](#where-things-are)

## Imports

```haskell
import Piecewise
import qualified Piecewise.Durations as D
import qualified Piecewise.Pitches as P
```

`Piecewise` exports everything here except pitches, durations and the functions
that make waveforms. It uses some common words, including `name`, `level`, `hold`,
`rest`, `line`, `times` and `stop`. If you define one of these in a tune, hide the
original, for example with `import Piecewise hiding (name)`.

## Music

`Music a` is a tree with values of type `a` at its leaves. A tune is a
`Music Note`, but melodies are often built as `Music Pitch` or from incomplete
notes first.

| Expression | Meaning |
|---|---|
| `a :+: b` | `a`, then `b` |
| `a :=: b` | both together; the shorter one loops to fit the longer |
| `line [x, y, z]` | single notes in sequence |
| `chain [a, b, c]` | passages in sequence |
| `stack [a, b, c]` | passages together, then [normalized](#effects-and-volume) |
| `times 4 a` | `a` four times |
| `f <$> a` | apply `f` to every note |
| `cycling [f, g] a` | apply `f`, `g`, `f`, `g`, ... to successive notes |
| `line [f, g] <*> a` | all of `a` with `f` applied, then all of `a` with `g` |
| `a >>= f` | replace each note `x` of `a` with the passage `f x` |

- `line`, `chain`, `stack` and `cycling` need a non-empty list, and `times` a count
  of at least 1. Otherwise they stop with an error when the music is rendered.
- `<$>` binds tightest, then `:+:`, then `:=:`. So `f <$> a :+: b :=: c` means
  `((f <$> a) :+: b) :=: c`.
- A looping layer is cut off when the longest ends, even part-way through a repeat.
- On layered music, `cycling` goes through the whole of one layer and then the
  next. To give each layer its own rhythm, use `cycling` before you combine them.

`cycling` and `<*>` differ in what they repeat:

```haskell
cycling [(+ 1), (* 2)] (line [10, 20, 30])   -- line [11, 40, 31]
line [(+ 1), (* 2)] <*> line [10, 20]        -- 11, 21, 20, 40
```

## Notes

| Function | Effect |
|---|---|
| `note p` | a note with only a pitch |
| `setVoice v` | set or replace the voice |
| `setDuration d` | set or replace the duration, in seconds |
| `setEnvelope e` | set or replace the envelope |
| `noteTranspose n` | move up by `n` semitones; down if negative |
| `rest` | a silent note that still needs a duration and an envelope |

The type records what a note is missing. `note P.a1` has type
`NoteOf Unset Unset Unset`, and `Note` is short for `NoteOf Voice Double Envelope`.
Only a `Note` can be rendered.

All the notes in one passage must have the same type. So `line [note P.a1, rest]`
does not compile, because `rest` has a voice and `note P.a1` does not. Set the
voice first:

```haskell
line [setVoice sineWave $ note P.a1, rest]
```

Setting a voice on the whole passage afterwards replaces the silence too. It is
often easier to make rests by cycling through voices that include `silence`:

```haskell
cycling (map setVoice [squareWave, silence]) (line $ map note [P.a2, P.a2, P.e2, P.e2])
```

## Pitches

A pitch is a frequency in Hz, so `note 440` is the same as `note P.a4`. Named
pitches run from `P.a0` (27.5 Hz) to `P.af7`, in equal temperament with A4 = 440 Hz.

- Sharps and flats are spelled `cs`, `ef`, `fs`, `af` and `bf`, with the octave
  after: `P.cs3`, `P.bf2`. Other spellings, such as `P.gs3`, are not defined.
- The octave number changes at C, as in scientific pitch notation: `P.b1` is
  followed by `P.c2`.
- The B above `P.a6` is misnamed in the source: it is `P.b7`, and there is no
  `P.b6`.

`P.transpose n p` moves a pitch by `n` semitones, multiplying it by 2^(n/12).
Fractions of a semitone work.

## Durations and tempo

Durations are in seconds, worked out from a fixed tempo of 140 bpm.

| Name | Length | Beats | Dotted | Triplet |
|---|---|---|---|---|
| `D.n1` | whole note, one bar | 4 | | |
| `D.n2` | half | 2 | `D.n2d` | |
| `D.n4` | quarter | 1 | `D.n4d` | `D.n4t` |
| `D.n8` | eighth | 1/2 | `D.n8d` | `D.n8t` |
| `D.n16` | sixteenth | 1/4 | | `D.n16t` |

`D.dot` and `D.triplet` do the same to any duration: 3/2 and 2/3 of its length.

The tempo is `bpm` in `src/Piecewise/Durations.hs`, and applies to every tune. To
change the tempo of one tune, scale its durations instead:

```haskell
atTempo :: Double -> Music Note -> Music Note
atTempo t = fmap (\n -> setDuration (duration n * D.bpm / t) n)
```

This does not move the bar lines used for [live playing](live.md).

## Voices

| Voice | Sound |
|---|---|
| `sineWave` | a sine wave |
| `organWave` | a sine with its 2nd, 4th and 8th harmonics |
| `squareWave` | an uneven square wave, low for 40% of each cycle and high for 60% |
| `squarePWWave` | the same, with the low part sweeping from 10% to 90% over 81 cycles |
| `saw1Wave` | a rising sawtooth |
| `saw2Wave` | a triangle wave, despite its name |
| `saw3Wave` | sweeps from nearly a sawtooth to nearly a triangle and back, over 30 cycles |
| `metalWave` | one short burst of noise, repeated |
| `pluckWave` | a plucked string (Karplus-Strong) |
| `sn` | a tuned snare, a variation on the pluck |
| `distSn`, `distSaw`, `distOrgan` | `sn`, `saw2Wave` and `organWave` with clipping distortion |
| `minorSquareStab`, `minorSawStab` | a minor chord on the note, from `squareWave` or `saw2Wave` |
| `silence` | nothing |

- `wobbleWave` currently sounds the same as `sineWave`. The intended waveform is
  `genWobbleWave`, which `tunes/Patterns.hs` wraps in a voice of its own.
- Sweeps are counted in cycles, so they are faster on higher notes.
- The noise is the same on every run.
- The square and sawtooth waves are not band-limited, so high notes contain some
  aliasing.

### Adding a voice

A voice is a name and a function from pitch and duration to samples. `genWaveForm`
makes that function from one or more cycles, each a function of an angle from 0 to
2π, and plays them in turn:

```haskell
import Piecewise.VoiceWaves (genWaveForm)

hollow :: Voice
hollow = Voice
    { voiceName = "hollow"
    , waveGen = genWaveForm [\x -> 0.3 * (sin x + sin (3 * x) / 3)]
    }
```

Keep the output within about -0.5 to 0.5, to leave room for mixing. Give each voice
its own name, because voices are shown and compared by name.

## Envelopes

An envelope rises from silence to a level, holds it, then falls back to silence.

| Envelope | Attack | Hold | Release | Level |
|---|---|---|---|---|
| `bwap1Env` | 0.091 s | 0.023 s | 0.091 s | 1 |
| `bwap2Env` | 0.050 s | 0.011 s | 0.045 s | 1 |
| `bwap3Env` | 0.002 s | 0.068 s | 0.045 s | 1 |
| `short1Env` | 0.023 s | 0 | 0.023 s | 1 |
| `constEnv1` | 0 | whole note | 0 | 1 |

Each of the first four has two quieter forms: add `2` for level 0.5 or `3` for
level 0.3, as in `bwap1Env2`. The constant ones are `constEnv0` (silent),
`constEnv1`, `constEnv2` (0.5), and `constEnv3` and `constEnv4` (both 0.3).

- **On a longer note**, the rest of the note is silent. This is what makes the
  `bwap` envelopes staccato.
- **On a shorter note**, the hold is cut first, then the attack and release shrink
  in proportion, so the envelope always ends with the note.
- **To fill the note**, use `sustained`, as in `setEnvelope (sustained bwap1Env)`.
  It holds until just before the note ends.
- The constant envelopes start and stop abruptly, which can click.

To make your own:

```haskell
swell :: Envelope
swell = Envelope { name = "swell", attack = 0.3, hold = 0, release = 0.1, level = 0.8 }
```

Envelopes are also shown and compared by name.

## Effects and volume

An effect applies to the mixed sound of a passage, and is part of the music, so
you can still transpose what is inside it.

| Function | Effect |
|---|---|
| `hardFlange n a` | mix with a copy delayed by `n` samples, then normalize |
| `fadeIn n a` | rise from silence over the first `n` samples |
| `backwards a` | play the sound in reverse |
| `With Normalize a` | normalize |

Lengths are in samples, of which there are 44,100 in a second. Despite its name,
the delay in `hardFlange` is constant. There is no fade-out, but you can make one:

```haskell
fadeOut :: Int -> Music a -> Music a
fadeOut n = backwards . fadeIn n . backwards
```

To normalize is to scale the passage so that its highest sample is 0.5. `stack`
does it and `:=:` does not. Full scale is 1, and `writeMusic` clips anything
beyond it, so use `stack` for most layering.

- Nest `stack` to balance a mix: in `stack [stack [a, b], c]`, the pair `a` and `b`
  is brought to a standard level before `c` is added.
- `minorSawStab` alone goes beyond full scale at level 1. Give it a quieter
  envelope or put it in a `stack`.

## Rendering

| Function | Result |
|---|---|
| `writeMusic path m` | writes a mono WAV file, 32-bit at 44,100 Hz |
| `musicToSamples m` | the samples, as an unboxed vector of `Double` |
| `live`, `stop`, `hush` | see [Playing live](live.md) |

## Where things are

| Module | Contents |
|---|---|
| `Piecewise.Music` | the `Music` type, combinators and effect names; knows nothing about sound |
| `Piecewise.Notes` | the `Note` type and its setters |
| `Piecewise.Pitches`, `Piecewise.Durations` | names for frequencies and lengths |
| `Piecewise.Envelopes` | envelopes |
| `Piecewise.VoiceWaves` | waveforms, noise, distortion, mixing |
| `Piecewise.Voices` | waveforms with names |
| `Piecewise.Render` | music to samples to WAV; gives the effects their meaning |
| `Piecewise.Live` | the live player |

To add an effect, add a constructor to `Effect` in `Piecewise.Music` and a case to
`applyEffect` in `Piecewise.Render`.
