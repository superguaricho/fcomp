
--------------------------------------------------------------------------------
-- |
-- Module      :  HarmTrace.Song
-- Copyright   :  (c) 2010-2012 Universiteit Utrecht, 2012 University of Oxford
-- License     :  GPL3
--
-- Maintainer  :  bash@cs.uu.nl, jpm@cs.ox.ac.uk
-- Stability   :  experimental
-- Portability :  non-portable
--
-- Summary: A song combines a melody with chords
--------------------------------------------------------------------------------

module HarmTrace.Song where

import HarmTrace.Base.MusicRep

-- Each chord can have multiple melody notes
data Song = Song Key [(ChordLabel, [MelodyNote])] deriving Show

data Melody = Melody Key [MelodyNote] deriving Show
data MelodyNote = MelodyNote Root Octave deriving Eq
type Octave = Int

instance Show MelodyNote where
  show (MelodyNote r o) = show r ++ show o
