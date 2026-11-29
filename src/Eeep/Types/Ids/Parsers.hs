{- |
Module: Eeep.Types.Ids.Parsers

Auxiliary types and parsers for table formats.
-}

module Eeep.Types.Ids.Parsers (
    -- * Parsers.
    -- lines,
    signature,
) where

-- Imports.
-- Hiding.
-- Base.
-- Libraries.
import Data.ByteString (ByteString)

-- non-Hackage libraries.
import Trisagion.Utils.Either ((:+:))
import Trisagion.IStreams.Chunk (Chunk)
import Trisagion.Parser (Parser)
import Trisagion.Parsers.Combinators (validate)
import Trisagion.Parsers.IStream (InputError, ValidationError (..), one)
import Trisagion.IStreams.Char (Chars)


{- | Type alias for a the line chunking stream. -}
type Lines = Chunk (Chars ByteString) ByteString

{- | The standardized Lines stream. -}
-- lines :: ByteString -> Chunk ByteString ByteString
-- lines = initialize (first (const ()) line)

{- | Parser for the signature. -}
signature :: Parser Lines (InputError :+: ValidationError ByteString) ()
signature = validate v one
    where
        v :: ByteString -> ValidationError ByteString :+: ()
        v = undefined
        -- v xs = if xs == pack "IDS v1.0" then Right () else Left $ ValidationError xs
