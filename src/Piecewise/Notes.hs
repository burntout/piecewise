module Piecewise.Notes where

import Piecewise.Envelopes
import qualified Piecewise.Pitches as P
import Piecewise.Voices

-- | A note whose voice, duration and envelope have the types @v@, @d@ and @e@.
-- Each of these is 'Unset' until it is given a value, so the type records what
-- is still missing.
data NoteOf v d e = Note { pitch :: P.Pitch, voice :: v, duration :: d, envelope :: e } deriving (Show, Eq)

-- | A complete note. Only complete notes can be rendered, so leaving out a
-- voice, duration or envelope is a type error that mentions 'Unset'.
type Note = NoteOf Voice Double Envelope

data Unset = Unset deriving (Show, Eq)

note :: P.Pitch -> NoteOf Unset Unset Unset
note p = Note { pitch = p, voice = Unset, duration = Unset, envelope = Unset }

rest :: NoteOf Voice Unset Unset
rest = setVoice silence (note 1)

noteTranspose :: Double -> NoteOf v d e -> NoteOf v d e
noteTranspose i n = n { pitch = P.transpose i (pitch n) }

-- The setters below change the type of the field they set. Setting a field
-- that already has a value replaces it.

setVoice :: Voice -> NoteOf v d e -> NoteOf Voice d e
setVoice v n = n { voice = v }

setDuration :: Double -> NoteOf v d e -> NoteOf v Double e
setDuration d n = n { duration = d }

setEnvelope :: Envelope -> NoteOf v d e -> NoteOf v d Envelope
setEnvelope e n = n { envelope = e }
