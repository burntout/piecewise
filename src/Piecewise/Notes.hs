module Piecewise.Notes where

import Piecewise.Envelopes
import qualified Piecewise.Pitches as P
import Piecewise.Voices

-- | A note starts as a bare pitch, and the rest is filled in while composing.
-- All four fields must be set before it can be rendered.
data Note = Note { pitch :: Maybe P.Pitch, voice :: Maybe Voice, duration :: Maybe Double, envelope :: Maybe Envelope } deriving (Show, Eq)

note :: P.Pitch -> Note
note p = Note { pitch = Just p, voice = Nothing, duration = Nothing, envelope = Nothing }

rest :: Note
rest = setVoice silence (note 1)

noteTranspose :: Double -> Note -> Note
noteTranspose i n = n { pitch = P.transpose i <$> pitch n }

setVoice :: Voice -> Note -> Note
setVoice v n = n { voice = Just v }

setDuration :: Double -> Note -> Note
setDuration d n = n { duration = Just d }

setEnvelope :: Envelope -> Note -> Note
setEnvelope e n = n { envelope = Just e }
