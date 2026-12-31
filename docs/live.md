# Playing live

You can loop a tune from GHCi and change it while it plays. This needs `aplay`,
from the `alsa-utils` package.

It has been tested with a stand-in for `aplay` that records what it is sent, but
not yet by ear on a real sound card.

## Commands

Start GHCi on a tune:

    cabal repl tune2

Everything defined in the tune file is then available at the prompt.

```haskell
live 1 tune                          -- loop it in slot 1
live 1 (noteTranspose 5 <$> tune)    -- replace it at a bar line
live 2 p1                            -- layer a second part
stop 2                               -- drop that part at a bar line
hush                                 -- stop everything now
```

A slot is any number you like. Slots play together, and `live` replaces only the
slot that you name.

## Editing the tune

1. Change the file and save it.
2. Type `:reload`.
3. Type `live 1 tune` again. Reloading alone does not change what is playing.

The music carries on throughout. If the file has a mistake in it, you see the
error and the old version keeps playing.

If you change the library in `src/`, restart GHCi.

## Timing

- **Changes wait for a bar line.** A bar is four beats, about 1.7 seconds at 140
  bpm. About a second of sound is already queued, so a change typed just before a
  bar line is heard at the one after.
- **All slots share one clock**, which starts with the first `live`. A replacement
  carries on from the same place in the passage, not from its beginning. To hear a
  tune from the start, type `hush` first.
- **Loops drift unless they are a whole number of bars.** In Tune2, `p1` lasts 8
  bars and stays aligned, but `tune` lasts 85.375 bars, so each repeat starts at a
  different point in the bar.

To check the length of a passage in bars, when it has no `:=:` or `stack` in it,
add up its durations:

```haskell
sum (duration <$> p1) / D.n1
```

## Volume

Slots are added together without being normalized. Up to 0.8 of full scale the mix
is unchanged; above that, peaks are bent smoothly so that they never clip. If a
mix sounds squashed, wrap the loud part in a quieter envelope, such as
`setEnvelope bwap1Env3 <$> p1`.

## Problems

- **An error that begins `aplay: createProcess`:** `aplay` is not installed or not
  on your `PATH`.
- **`aplay stopped, so nothing is playing`:** `aplay` could not use the sound card,
  or was ended. Its own message is usually just above. `live` starts it again.
