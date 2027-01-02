{-# LANGUAGE OverloadedStrings #-}
{- lintGTX: fast fail-early lint of the GTX annotation databases, run by `sync.sh` right after compiling (& before any build).

The full `checkMetadata` takes ~20 minutes & a site build longer, so a GTX file broken by a hand edit, a `gwsed` or an
external script (eg. an explicit `id` key containing a '/', which `isValidID` rejects) was only discovered when the build
died. This only parses the 4 databases with the real `GTX` reader, forcing every record (which runs the format checks:
record structure, checked misc entries including IDs and DOIs), plus a few cheap per-record checks (a `created` which is not a date,
the sign of a record whose lines were shifted by a line break inside a field; an inflation-adjusted amount which is not a
number), so it takes seconds. Errors exit non-zero; suspicious-but-legal fields (authors which look mangled, or are a date or PDF software; a missing DOI) are printed as warnings.

Usage (from the wiki root): `lintGTX` -}
module Command.LintGTX (main) where

import Control.DeepSeq (force)
import Control.Exception (evaluate, try, ErrorCall(ErrorCall))
import Control.Monad (forM, unless)
import qualified Data.Text as T (intercalate, isInfixOf, null, pack, Text)
import System.Exit (exitFailure)

import Text.Pandoc.Walk (query)

import Boundary (fileT)
import GTX (readGTX)
import Inflation (inflationMalformed)
import LinkMetadata (authorLooksDated, authorLooksMangled, authorLooksScraped, authorsSingleWord)
import LinkMetadataTypes (MetadataList)
import Metadata.Author (cleanAuthors)
import Metadata.Date (isDate)
import Metadata.DOI (doiFromURL)
import Path (pathText, Path)
import Utils (inlinesToText, logError, logWarning, showT, toPandoc, Topic(Markup, Metadata))

databases :: [FilePath]
databases = ["metadata/me.gtx", "metadata/full.gtx", "metadata/half.gtx", "metadata/auto.gtx"]

main :: IO ()
main = do
  results <- forM databases $ \f -> do
    let name = fileT f
    parsed <- try (readGTX f >>= evaluate . force) :: IO (Either ErrorCall MetadataList)
    case parsed of
      Left (ErrorCall msg) -> logError Markup "main" (name <> ": unparseable") [T.pack msg] >> return False -- OK: an exception message
      Right ml -> do
        -- Forcing readGTX also checks every misc field, including DOIs.
        let mangled = [ (u, a) | (u, (_,a,_,_,_,_,_)) <- ml, authorLooksMangled (cleanAuthors a) ]
            dated   = [ (u, a) | (u, (_,a,_,_,_,_,_)) <- ml, authorLooksDated a ]
            scraped = [ (u, a) | (u, (_,a,_,_,_,_,_)) <- ml, authorLooksScraped (name == "metadata/auto.gtx") u a ]
            single  = [ (u, T.intercalate ", " as) | (u, (_,a,_,_,_,_,_)) <- ml, let as = authorsSingleWord u a, not (null as) ]
            noDOI   = [ (u, doi) | (u, (_,_,_,_,kvs,_,_)) <- ml, Nothing <- [lookup "doi" kvs], Just doi <- [doiFromURL (pathText u)] ] -- new entries get it automatically, so this was added by hand
            -- `created` is machine-filled ISO; anything else means the record's lines have shifted (eg. a line break in a title
            -- written by some external tool), so every field after it is wrong too:
            shifted = [ (u, "title: " <> t <> " / author: " <> a <> " / date: " <> d <> " / created: " <> dc)
                      | (u, (t,a,d,dc,_,_,_)) <- ml, not (T.null dc || isDate dc) ]
            -- non-ISO publication dates are legal (`readGTXSlow` parses them), but usually also a sign of shifting:
            oddDates = [ (u, d) | (u, (_,_,d,_,_,_,_)) <- ml, not (T.null d || isDate d) ]
            -- (only parses the few thousand fields with an amount, as parsing every abstract takes minutes)
            amounts = [ (u, inlinesToText [x]) | (u, (t,_,_,_,_,_,abst)) <- ml, field <- [t, abst], any (`T.isInfixOf` field) ["=\"$", "=\"₿"]
                      , x <- query (\i -> [i | inflationMalformed i]) (toPandoc field) ]
        unless (null amounts) $ logError Markup "main" (name <> ": malformed inflation-adjusted amount (only a number is allowed inside the link: no range, text, or HTML comment)") (showPairs amounts)
        unless (null shifted) $ logError Metadata "main" (name <> ": shifted records (`created` is not a date)") (showPairs shifted)
        unless (null oddDates) $ logWarning Metadata "main" (name <> ": non-ISO dates") (showPairs oddDates)
        unless (null mangled) $ logWarning Metadata "main" (name <> ": mangled-looking authors") (showPairs mangled)
        unless (null dated) $ logWarning Metadata "main" (name <> ": dates in the author field") (showPairs dated)
        unless (null scraped) $ logWarning Metadata "main" (name <> ": PDF author is the software or account which made the file") (showPairs scraped)
        unless (null single) $ logWarning Metadata "main" (name <> ": single-word author (truncated byline or PDF account name? else link or blacklist it)") (showPairs single)
        unless (null noDOI) $ logWarning Metadata "main" (name <> ": missing DOI, which is evident from the URL") (showPairs noDOI)
        return (null shifted && null amounts)
  unless (and results) exitFailure
  where showPairs :: [(Path, T.Text)] -> [T.Text]
        showPairs = map (\(u, x) -> showT (pathText u) <> " : " <> x)
