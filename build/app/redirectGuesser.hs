{-# LANGUAGE OverloadedStrings #-}
-- redirectGuesser.hs: Semi-automate writing nginx redirect rules to fix incoming broken URL requests on Gwern.net.
-- For existing rules, see <https://gwern.net/static/nginx/redirect/move.conf> <https://gwern.net/static/nginx/redirect/broken.conf>
--
-- Because the set of redirects is so large already (>30k), there will often be a close but not exact match, of the sort hard to have written a regexp in advance for (and my past attempts to write very clever regexps have often backfired on me).
-- We take the corpus quite literally. Instead of attempting fancy Transformer stuff (possible but I'm still chary), we simply ad hoc parse the set of rules as pairs, look for any exact filename matches else run a fuzzy <https://en.wikipedia.org/wiki/Levenshtein_distance> match between match & current error, and guess that the destination is what we need to fix the error.
-- The emitted rules will, of course, need to be reviewed & fixed by hand, but about half of them (the more tedious half) will already be written correctly.
--
-- example use: $ cd ~/wiki/ && xclip -o | sort --unique | redirectGuesser
-- Parallel matching: redirectGuesser +RTS -N4 -RTS < errors.txt
-- ...
-- "~^/doc/history/medici/1963-deroover-theriseanddeclineofthemedici-bank\.pdf.*$" "";
-- "~^/doc/iq/1994-herrnstein-murray-bellcurve\.pdf.*$" "";
-- "~^/doc/iq/1994-herrnsteinbellcurve\.pdf.*$" "";
-- "~^/metadata/annotation/%252Fw%252Fapi.php.html$" "";
-- ...
-- "~^//doc/ai//about$" "/about";
-- "~^/0.0_phpinfo.php$" "";
-- "~^/0_info.php$" "";
-- "~^/Changelog.xml$" "/changelog";
-- "~^/ID3/about.php$" "/about";
-- ...
-- "~^/.cymru$" "404";
-- "~^/note//rtx$" "/note/note";
-- "~^/static/font/dropcap/ninit/dark/C-28-scifi.png$" "/static/font/dropcap/ninit/dark/index";
-- "~^/static/font/dropcap/ninit/light/C-3-abstract.png$" "/static/font/dropcap/ninit/light/C-abstract-light-6.png";

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List.NonEmpty (NonEmpty)
import System.Environment (getArgs)
import System.Exit (die)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, isSuffixOf, sortOn)
import Data.List.Split (splitOn)
import Data.Containers.ListUtils (nubOrd)
import qualified Data.Set as S (fromList, notMember, toAscList)
import GHC.Conc (getNumCapabilities)
import System.Directory (doesDirectoryExist, getDirectoryContents)
import System.FilePath ((</>), takeFileName)

import Control.Parallel.Strategies (parBuffer, rdeepseq, using)

import RedirectGuesser (bestMatch, buildRuleIndex, reviewMatch, RedirectMatch(..), Evidence(..))
import qualified Config.Misc as C (root)
import Utils (replaceChecked)

-- Trim leading/trailing whitespace (kills CRLF issues too).
strip :: String -> String
strip = dropWhileEnd isSpace . dropWhile isSpace

listFilesRecursivelyWithBasename :: FilePath -> IO [(FilePath, FilePath)]
listFilesRecursivelyWithBasename dir = do
  contents <- getDirectoryContents dir
  let files = filter (`notElem` [".", "..", ".git", "_cache", "_site"]) contents
  paths <- forM files $ \file -> do
    let path = dir </> file
    isDirectory <- doesDirectoryExist path
    if isDirectory
      then listFilesRecursivelyWithBasename path
      else return [(takeFileName path, replaceChecked C.root "/" path)]
  return $ concat paths

-- One JSON object per request. No nginx rules are emitted in review mode.
reviewRow :: String -> RedirectMatch -> Value
reviewRow err outcome = case outcome of
  Missing -> row "missing" []
  Unique a -> row "unique" [a]
  Ambiguous a b rest -> row "ambiguous" (a:b:rest)
  where
    row :: String -> [(String,NonEmpty Evidence)] -> Value
    row kind candidates = object ["request" .= err, "match" .= kind,
      "candidates" .= [object ["target" .= target, "evidence" .= fmap why reasons] | (target,reasons) <- candidates]]
    why Basename = object ["kind" .= ("basename" :: String)]
    why (ExactRule source) = object ["kind" .= ("exact" :: String), "rule" .= (source ++ "$\"")]
    why (NearbyRule distance source) = object ["kind" .= ("fuzzy" :: String), "distance" .= distance, "rule" .= (source ++ "$\"")]

main :: IO ()
main =
  do args <- getArgs
     review <- case args of
       [] -> pure False
       ["--review"] -> pure True
       _ -> die "usage: redirectGuesser [--review] < missing-paths"
     raw <- getContents
     let errors = S.toAscList . S.fromList . filter (not . null) . map strip . lines $ raw

     files <- listFilesRecursivelyWithBasename C.root

     one <- readFile "static/nginx/redirect/move.conf"
     two <- readFile "static/nginx/redirect/broken.conf"

     -- Optional: suppress exact-line duplicates already present in existing files.
     let existingLines = S.fromList . map strip . lines $ one ++ two

     let normalize = filter (`notElem` ("~^.*?+[]\"" :: String))
         -- Retain the complete suffix (including comments) for legacy output.
         -- In review mode compare destinations without nginx punctuation.
         redirects = [(source, if review then destination else suffix)
                     | line <- lines (one ++ two)
                     , [source,suffix] <- [splitOn "$\" \"" line]
                     , destination:_ <- [splitOn "\";" suffix]
                     , if review then destination `notElem` ["/404","404"] else suffix `notElem` ["/404\";","404\";"]]
     index <- evaluate $ force $ buildRuleIndex normalize files redirects
     workers <- getNumCapabilities
     if review
       then mapM_ BL.putStrLn ([encode (reviewRow err (reviewMatch index err)) | err <- errors]
                           `using` parBuffer (4 * workers) rdeepseq)
       else do
         let results :: [(String, Maybe (Int,String,String))]
             results = [ (err, bestMatch index err) | err <- errors ]
                       `using` parBuffer (4 * workers) rdeepseq

         -- failures first; then closer matches; then lexicographic by err
         let resultsSorted =
               sortOn (\(err, m) ->
                         case m of
                           Nothing      -> (0 :: Int, maxBound :: Int, err)
                           Just (d,_,_) -> (1 :: Int, d, err))
                      results

         let mkRule err m =
               case m of
                 Nothing ->
                   "\"~^" ++ mkPattern err ++ "\" \"\";"
                 Just (_,_,tgt) ->
                   "\"~^" ++ mkPattern err ++ "\" \"" ++ tgt

         let generated = map (uncurry mkRule) resultsSorted

         -- De-dupe output, and drop rules already present verbatim in existing config.
         let generated' = nubOrd . filter (`S.notMember` existingLines) $ generated

         mapM_ putStrLn generated'

-- Build the regex body after the leading "~^".
-- Special-case: if the *path part* ends in .pdf, emit \.pdf.*$ so queries/fragments/etc still match.
mkPattern :: String -> String
mkPattern err =
  let (path, _rest) = break (\c -> c == '?' || c == '#') err
  in if ".pdf" `isSuffixOf` path
        then escapeRegex (take ((length path :: Int) - (length (".pdf"::String) :: Int)) path) ++ "\\.pdf.*$"
        else escapeRegex err ++ "$"

-- Escape a literal PCRE fragment, then encode it for a quoted nginx map key.
-- nginx parses the quoted argument before PCRE sees it: a literal backslash
-- therefore needs both layers, whereas a quote needs only nginx escaping.
escapeRegex :: String -> String
escapeRegex = concatMap nginxQuoted . concatMap pcreLiteral
  where
    pcreLiteral c
      | c `elem` ("\\.?*+|()[]{}^$~" :: String) = ['\\', c]
      | otherwise = [c]
    nginxQuoted '\\' = "\\\\"
    nginxQuoted '"'  = "\\\""
    nginxQuoted c    = [c]

