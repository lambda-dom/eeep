{- |
Module: Eeep.IStreams.Lines

The @Lines@ stream.
-}

module Eeep.IStreams.Lines (
    -- * IStreams.
    Lines,

    -- ** Constructors.
    initialize,

    -- ** Functions.
    unconsL,
) where

-- Imports.
-- Libraries.
import Data.ByteString (ByteString)

-- non-Hackage libraries.
import Trisagion.IStreams.Chars (Chars (..))
import Trisagion.Parser (parse)
import Trisagion.Parsers.Char (line)


{- | The @Lines@ stream. -}
data Lines = Lines {-# UNPACK #-} !Int !(Chars ByteString)
    deriving stock (Eq, Show)


-- | The uncons function.
unconsL :: Lines -> Maybe (ByteString, Lines)
unconsL (Lines n xs) = let p = parse line xs in
    case p of
        Left  _             -> Nothing
        Right (Chars x, ys) -> Just $ (x, Lines (succ n) ys)


{- | Initialize a t'Lines' stream. -}
initialize :: ByteString -> Lines
initialize = Lines 0 . Chars
