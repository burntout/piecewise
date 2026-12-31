-- | Everything needed to write a tune, except the pitch and duration names.
-- Those are short and collide easily, so import them qualified:
--
-- > import Piecewise
-- > import qualified Piecewise.Durations as D
-- > import qualified Piecewise.Pitches as P
module Piecewise
    ( module Piecewise.Envelopes
    , live, stop, hush
    , module Piecewise.Music
    , module Piecewise.Notes
    , module Piecewise.Render
    , module Piecewise.Voices
    ) where

import Piecewise.Envelopes
import Piecewise.Live (hush, live, stop)
import Piecewise.Music
import Piecewise.Notes
import Piecewise.Render
import Piecewise.Voices
