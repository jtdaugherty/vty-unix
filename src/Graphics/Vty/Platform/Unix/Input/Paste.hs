-- | This module provides bracketed paste support as described at
--
-- http://cirw.in/blog/bracketed-paste
--
-- This module is exposed for testing purposes only; applications should
-- never need to import this directly.
module Graphics.Vty.Platform.Unix.Input.Paste
  ( parseBracketedPaste
  , bracketedPasteStarted
  , bracketedPasteStartPrefix
  , bracketedPasteFinished
  , bracketedPasteFinishedAfter
  )
where

import qualified Data.ByteString.Char8 as BS8
import Data.ByteString.Char8 (ByteString)

import Graphics.Vty.Input.Events
import Graphics.Vty.Platform.Unix.Input.Classify.Types

bracketedPasteStart :: ByteString
bracketedPasteStart = BS8.pack "\ESC[200~"

bracketedPasteEnd :: ByteString
bracketedPasteEnd = BS8.pack "\ESC[201~"

-- | Does the input start a bracketed paste?
bracketedPasteStarted :: ByteString -> Bool
bracketedPasteStarted = BS8.isPrefixOf bracketedPasteStart

-- | Wait for a partial opener instead of treating it as ordinary keys.
-- A lone Escape is ambiguous and is handled by the input loop's lookahead.
bracketedPasteStartPrefix :: ByteString -> Bool
bracketedPasteStartPrefix s = BS8.length s > 1 && s `BS8.isPrefixOf` bracketedPasteStart

-- | Does the input contain a complete bracketed paste?
bracketedPasteFinished :: ByteString -> Bool
bracketedPasteFinished = BS8.isInfixOf bracketedPasteEnd

-- | Look for the closing marker across read boundaries. The previous
-- chunks are newest first; only a marker-length suffix is relevant.
bracketedPasteFinishedAfter :: [ByteString] -> ByteString -> Bool
bracketedPasteFinishedAfter previous current =
    bracketedPasteFinished (suffix (BS8.length bracketedPasteEnd - 1) previous <> current)
    where
        suffix _ [] = BS8.empty
        suffix n (chunk:rest)
            | BS8.length chunk >= n = BS8.drop (BS8.length chunk - n) chunk
            | otherwise = suffix (n - BS8.length chunk) rest <> chunk

-- | Parse a bracketed paste. This should only be called on a string if
-- both 'bracketedPasteStarted' and 'bracketedPasteFinished' return
-- 'True'.
parseBracketedPaste :: ByteString -> KClass
parseBracketedPaste s =
    Valid (EvPaste p) (BS8.drop endLen rest')
    where
        startLen = BS8.length bracketedPasteStart
        endLen   = BS8.length bracketedPasteEnd
        (_, rest ) = BS8.breakSubstring bracketedPasteStart s
        (p, rest') = BS8.breakSubstring bracketedPasteEnd . BS8.drop startLen $ rest
