{- |
Module: Eeep.IStreams.Lines

The @Lines@ stream.
-}

module Eeep.IStreams.Lines (
    -- * IStreams.
    Lines,

    -- ** Constructors.
    initialize,
) where

-- Imports.
-- Libraries.
import Data.ByteString (ByteString)

-- non-Hackage libraries.
import Data.MonoFunctor (MonoFunctor (..))
import Trisagion.IStream (IStream (..))
import Trisagion.HasOffset (HasOffset (..))
import Trisagion.IStreams.Chars (Chars (..))
import Trisagion.Parser (parse)
import Trisagion.Parsers.Char (line)


{- | The @Lines@ stream. -}
data Lines = Lines {-# UNPACK #-} !Int !(Chars ByteString)
    deriving stock (Eq, Show)


-- Instances.
instance MonoFunctor (Chars ByteString) Lines where
    {-# INLINE monomap #-}
    monomap :: (Chars ByteString -> Chars ByteString) -> Lines -> Lines
    monomap f (Lines n xs) = Lines n (f xs)

instance HasOffset Lines where
    {-# INLINE offset #-}
    offset :: Lines -> Int
    offset (Lines n _) = n

instance IStream (Chars ByteString) Lines where
    {-# INLINE uncons #-}
    uncons :: Lines -> Maybe (Chars ByteString, Lines)
    uncons (Lines n xs) =
        case parse line xs of
            Left  _       -> Nothing
            Right (x, ys) -> Just $ (x, Lines (succ n) ys)


{- | Initialize a t'Lines' stream. -}
initialize :: ByteString -> Lines
initialize = Lines 0 . Chars
