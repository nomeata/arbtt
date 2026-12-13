{-# LANGUAGE ScopedTypeVariables #-}
-- | A thin wrapper around "Text.Regex.Pcre2" working on "Data.MyText".
module Text.Regex.Pcre2.MyText
    ( Regex
    , compile
    , match
    ) where

import qualified Data.MyText as T
import Data.MyText (Text)
import qualified Data.Text as TT
import qualified Data.Text.Encoding as TT
import Data.List.NonEmpty (NonEmpty(..))
import Control.Exception (evaluate, try)
import System.IO.Unsafe (unsafePerformIO)
import qualified Text.Regex.Pcre2 as P

data Regex = Regex Text (TT.Text -> Maybe (NonEmpty TT.Text))

instance Show Regex where
    showsPrec d (Regex pat _) = showParen (d > 10) $
        showString "Regex " . showsPrec 11 pat

-- | Compiles a perl-compatible regular expression (in UTF-8 mode).
-- Compile errors are reported via 'Left'.
compile :: Text -> Either String Regex
compile pat =
    -- pcre2 compiles the pattern lazily and throws on errors when first
    -- applied, so force that here to report errors early
    case unsafePerformIO (try (evaluate (matcher TT.empty))) of
        Left (e :: P.SomePcre2Exception) -> Left (show e)
        Right _ -> Right (Regex pat matcher)
  where
    -- partial application shares the compiled pattern
    matcher = P.captures (TT.decodeUtf8 (T.toBytestring pat))

-- | Matches the regex against the subject. Returns the captured subpatterns
-- (unset ones being empty), but not the whole match.
match :: Regex -> Text -> Maybe [Text]
match (Regex _ matcher) subject =
    (\(_ :| groups) -> map (T.Text . TT.encodeUtf8) groups) <$>
        matcher (TT.decodeUtf8 (T.toBytestring subject))
