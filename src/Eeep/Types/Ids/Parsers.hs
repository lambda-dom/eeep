{- |
Module: Eeep.Types.Ids.Parsers

Auxiliary types and parsers for table formats.
-}

module Eeep.Types.Ids.Parsers (
    -- * Parsers.
    signature,
    row,
) where

-- Imports.
-- Base.
import Data.Bifunctor (Bifunctor (..))
import Data.String (IsString (..))
import Data.Void (absurd)

-- Libraries.
import Data.ByteString (ByteString)

-- non-Hackage libraries.
import Trisagion.Utils.Either ((:+:))
import Trisagion.IStreams.Chars (Chars (..))
import Trisagion.Parser (Parser)
import Trisagion.Parsers.Combinators (validate)
import Trisagion.Parsers.IStream (InputError, ValidationError (..), one)
import Trisagion.Parsers.Char (spaces, positive, notSpaces)

-- Package.
import Eeep.IStreams.Lines (Lines)


{- | Parser for the signature. -}
signature :: Parser Lines (InputError :+: ValidationError ByteString) ()
signature = validate v one
    where
        v :: Chars ByteString -> ValidationError ByteString :+: ()
        v (Chars xs) = if xs == fromString "IDS v1.0" then Right () else Left $ ValidationError xs

{- | Parser for an ids row. -}
row :: Parser (Chars ByteString) (InputError :+: ValidationError Char) (Int, ByteString)
row = do
    _        <- first absurd spaces
    n        <- positive
    _        <- first absurd spaces
    Chars xs <- first absurd notSpaces
    _        <- first absurd spaces
    pure (fromIntegral n, xs)
