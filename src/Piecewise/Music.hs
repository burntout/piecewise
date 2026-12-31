{-# LANGUAGE DeriveTraversable #-}
-- | Music as data: a tree saying which things sound in sequence and which
-- sound together. Nothing here knows about samples; see "Piecewise.Render".
module Piecewise.Music where

import Data.List (mapAccumL)

-- | ':+:' binds tighter than ':=:', and both bind looser than '<$>', so
--
-- > f <$> a :+: b :=: c    means    ((f <$> a) :+: b) :=: c
infixr 3 :+:
infixr 2 :=:

data Music a
    = Prim a                  -- ^ a single note
    | Music a :+: Music a     -- ^ in sequence
    | Music a :=: Music a     -- ^ together; shorter parts loop to fit the longest
    | With Effect (Music a)   -- ^ an effect on the mixed sound of a passage
    deriving (Show, Eq, Functor, Foldable, Traversable)

-- | Effects are names rather than functions, so that music can be shown and
-- compared. "Piecewise.Render" gives them their meaning. Lengths are in samples.
data Effect
    = Normalize        -- ^ scale so that the highest sample is 0.5
    | HardFlange Int   -- ^ mix with a copy of itself, delayed by this much
    | FadeIn Int       -- ^ rise linearly from silence over this length
    | Reverse          -- ^ play backwards
    deriving (Show, Eq)

-- | Substitution: @m >>= f@ replaces each note of @m@ with the passage @f@
-- makes from it. So '<*>' works as it does for lists, with every function
-- applied to the whole passage in turn:
--
-- > line [noteTranspose 0, noteTranspose 7] <*> riff
--
-- plays the riff, then plays it again a fifth higher.
instance Monad Music where
    Prim a    >>= f = f a
    (a :+: b) >>= f = (a >>= f) :+: (b >>= f)
    (a :=: b) >>= f = (a >>= f) :=: (b >>= f)
    With e m  >>= f = With e (m >>= f)

instance Applicative Music where
    pure = Prim
    fs <*> xs = fs >>= \f -> f <$> xs

-- | Play passages one after another. There must be at least one.
chain :: [Music a] -> Music a
chain [] = error "Piecewise.Music.chain: no music"
chain ms = foldr1 (:+:) ms

-- | Play single notes one after another. There must be at least one.
line :: [a] -> Music a
line = chain . map Prim

-- | Play passages together, then normalize the volume of the mix. Use ':=:'
-- directly to layer without normalizing. There must be at least one passage.
stack :: [Music a] -> Music a
stack [] = error "Piecewise.Music.stack: no music"
stack ms = With Normalize $ foldr1 (:=:) ms

-- | Repeat a passage. The count must be at least 1.
times :: Int -> Music a -> Music a
times n = chain . replicate n

-- | Apply each function in turn to successive notes, starting again when the
-- functions run out. Notes are visited in the order they are written, so for
-- music with layers this goes through one layer and then the next.
cycling :: [a -> b] -> Music a -> Music b
cycling [] _ = error "Piecewise.Music.cycling: no functions"
cycling fs m = snd $ mapAccumL step (cycle fs) m
    where
        step (g:gs) a = (gs, g a)
        step []     _ = error "Piecewise.Music.cycling: unreachable, cycle is infinite"

hardFlange :: Int -> Music a -> Music a
hardFlange = With . HardFlange

fadeIn :: Int -> Music a -> Music a
fadeIn = With . FadeIn

backwards :: Music a -> Music a
backwards = With Reverse
