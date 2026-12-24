{-# LANGUAGE OverloadedStrings #-}
{- Boundary: the `String`↔`Text` quarantine.

The backend's text is strict `Data.Text` throughout (see CONTRIBUTING.md); `String` survives only where a library demands it
(`System.Environment`, `System.Directory`, `FilePath`s). Each such boundary is wrapped here once, with a `Text` type, so that
ordinary code contains no `T.pack`/`T.unpack` at all: `Test.testRewriteLists` counts conversions in every other module (a
justified one marked `-- OK: reason`), but not in this one. Add a wrapper here instead of converting at a call site when a
boundary recurs. (`Utils` re-exports the general-purpose ones, so most modules get them from there.)

Only pure adapters belong here: a conversion inside real logic (eg. compiling a regex in `Utils.sed`) stays where it is,
marked. -}
module Boundary (getArgsT, fileT, doesFileExistT, doesDirectoryExistT, sitePathToFile
                , tshow, tshowPretty, errorT, readMaybeT, readT, parseDayT, formatDayT, runShell, runShellEnv
                , urlEncodeT, percentDecode, unEscapeT
                , parseURIT, parseURIReferenceT, uriOriginT, uriPathT, uriQueryT, uriFragmentT, isURIT, uriHostT, isURIReferenceT, escapeUnicode, escapedURIString, escapeNonASCII, escapedNonASCII) where

import qualified Data.ByteString.Lazy as BL (ByteString)
import Data.FileStore.Utils (runShellCommand)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T (Text, any, isInfixOf, isPrefixOf, pack, stripPrefix, takeWhile, unpack)
import GHC.Stack (HasCallStack)
import Network.HTTP (urlDecode, urlEncode)
import Data.Char (isAscii)
import Data.Time (Day, FormatTime, defaultTimeLocale, formatTime, parseTimeM)
import Network.URI (URI, isURI, isURIReference, isUnescapedInURI, escapeURIString, parseURI, parseURIReference, uriAuthority, uriFragment, uriPath, uriQuery, uriRegName, uriToString, unEscapeString)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.Environment (getArgs)
import System.Exit (ExitCode)
import Text.Read (readMaybe)
import Text.Show.Pretty (ppShow)

-- | The command-line arguments.
getArgsT :: IO [T.Text]
getArgsT = map T.pack <$> getArgs

-- | A file name as text: for a message, or as the site-relative path of a URL.
fileT :: FilePath -> T.Text
fileT = T.pack

doesFileExistT, doesDirectoryExistT :: T.Text -> IO Bool
doesFileExistT      = doesFileExist . T.unpack
doesDirectoryExistT = doesDirectoryExist . T.unpack

-- | The file on disk (relative to the wiki root) of a site path: strip a leading '/' & any '?query' or '#fragment'.
-- Strip only the URL delimiters. A generated filename can itself contain percent escapes.
-- Its writer owns the filename/href conversion (see LinkBacklink.fragmentHref). This helper
-- neither decodes escapes nor resolves an essay route to its Markdown source.
-- > sitePathToFile "/doc/foo.pdf?v=2#page=2" → "doc/foo.pdf"; sitePathToFile "doc/foo.pdf" → "doc/foo.pdf"
sitePathToFile :: HasCallStack => T.Text -> FilePath
sitePathToFile p
  | "//" `T.isPrefixOf` p || "://" `T.isInfixOf` file = errorT ("Boundary.sitePathToFile: not a site path: " <> p)
  | otherwise = T.unpack file
  where file = T.takeWhile (\c -> c /= '#' && c /= '?') (fromMaybe p (T.stripPrefix "/" p))

-- * Messages

tshow :: Show a => a -> T.Text
tshow = T.pack . show

-- | `Text.Show.Pretty.ppShow`: a large value laid out over several lines, for a message.
tshowPretty :: Show a => a -> T.Text
tshowPretty = T.pack . ppShow

-- | `error` with a `Text` message (which is what most messages are assembled from: URLs, titles, `tshow`n values).
errorT :: HasCallStack => T.Text -> a
errorT = error . T.unpack

-- * Parsing & processes

readMaybeT :: Read a => T.Text -> Maybe a
readMaybeT = readMaybe . T.unpack

-- | `read`, for our own `show`n databases: a parse failure is fatal.
readT :: (HasCallStack, Read a) => T.Text -> a
readT = read . T.unpack

-- | Parse a date in a `Data.Time` format such as "%Y-%m-%d" (as with any `parseTimeM`, surrounding whitespace is accepted).
parseDayT :: String -> T.Text -> Maybe Day
parseDayT format = parseTimeM True defaultTimeLocale format . T.unpack

-- | 'YYYY-MM-DD'.
formatDayT :: FormatTime t => t -> T.Text
formatDayT = T.pack . formatTime defaultTimeLocale "%Y-%m-%d"

-- | Run a program (in the current directory, with the current environment, or an explicit one) with `Text` arguments.
runShell :: FilePath -> [T.Text] -> IO (ExitCode, BL.ByteString, BL.ByteString)
runShell = runShellEnv Nothing
runShellEnv :: Maybe [(String, String)] -> FilePath -> [T.Text] -> IO (ExitCode, BL.ByteString, BL.ByteString)
runShellEnv env command = runShellCommand "./" env command . map T.unpack

-- * Percent-encoding

-- | `Network.HTTP.urlEncode`: percent-encode a whole URL into 1 path/query component.
urlEncodeT :: T.Text -> T.Text
urlEncodeT = T.pack . urlEncode . T.unpack

-- | `Network.HTTP.urlDecode`, entered only by the few names which it would change: those with an escape, or with a raw
-- non-ASCII character (which it treats as a byte, & so replaces: kept for an identical list of candidate image keys).
percentDecode :: T.Text -> T.Text
percentDecode t = if T.any (\c -> c == '%' || c > '\x7f') t then T.pack (urlDecode (T.unpack t)) else t

-- | `Network.URI.unEscapeString`: decode every percent-escape, as UTF-8 ('J%C3%BCrgen' → 'Jürgen', '%28' → '(').
unEscapeT :: T.Text -> T.Text
unEscapeT = T.pack . unEscapeString . T.unpack

-- * `Network.URI`: a URL is unpacked for its parser, & a component of the answer packed again

-- (Non-ASCII text is escaped first: `Network.URI` predates IRIs & would reject 'https://en.wikipedia.org/wiki/Jürgen',
-- the canonical spelling of such a URL (`Metadata.URLEscape`). So a component of the answer has it escaped.)
parseURIReferenceT :: T.Text -> Maybe URI
parseURIReferenceT = parseURIReference . escapedNonASCII

-- | An absolute URI only.
parseURIT :: T.Text -> Maybe URI
parseURIT = parseURI . escapedNonASCII

uriPathT, uriQueryT, uriFragmentT :: URI -> T.Text -- (with the leading '/', '?' & '#', if any)
uriPathT     = T.pack . uriPath
uriQueryT    = T.pack . uriQuery
uriFragmentT = T.pack . uriFragment

isURIT :: T.Text -> Bool
isURIT = isURI . escapedNonASCII

-- | A URL for the `String` parsers of `Network.URI` & `Network.URI.TLD`, which predate IRIs: only its non-ASCII text
-- is escaped (not, as by `escapedURIString`, also spaces, quotes or a stray '%': those must still fail to parse).
escapedNonASCII :: T.Text -> String
escapedNonASCII = escapeURIString isAscii . T.unpack

escapeNonASCII :: T.Text -> T.Text
escapeNonASCII = T.pack . escapedNonASCII

-- | The host name ('en.wikipedia.org'), if the URI has an authority.
uriHostT :: URI -> Maybe T.Text
uriHostT = fmap (T.pack . uriRegName) . uriAuthority

-- | The scheme & authority of a URI, moved to another host: 'https://en.wikipedia.org:80/wiki/X' → 'https://HOST:80'.
uriOriginT :: T.Text -> URI -> T.Text
uriOriginT host uri = T.pack $ uriToString id uri{ uriAuthority = fmap (\auth -> auth{ uriRegName = T.unpack host }) (uriAuthority uri)
                                                 , uriPath = "", uriQuery = "", uriFragment = "" } ""

isURIReferenceT :: T.Text -> Bool
isURIReferenceT = isURIReference . escapedURIString

escapeUnicode :: T.Text -> T.Text
escapeUnicode = T.pack . escapedURIString

-- | The escaped URL as `Network.URI` wants it, a `String`: its parsers are the only consumers, so the escaped form is
-- never packed just to be unpacked again.
escapedURIString :: T.Text -> String
escapedURIString = escapeURIString isUnescapedInURI . T.unpack
