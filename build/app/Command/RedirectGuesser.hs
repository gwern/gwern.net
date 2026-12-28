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

module Command.RedirectGuesser (main) where

import Control.DeepSeq (force)
import Control.Exception (evaluate)
import Control.Monad (forM)
import qualified Data.ByteString.Lazy.Char8 as BL (putStrLn)
import Data.Char (isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.List (dropWhileEnd, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (isJust)
import qualified Data.Set as S (fromList, notMember, toAscList)
import GHC.Conc (getNumCapabilities)
import System.Directory (doesDirectoryExist, getDirectoryContents)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath (takeFileName, (</>))

import Control.Parallel.Strategies (parBuffer, rdeepseq, using)

import Data.Aeson (encode, object, Value, (.=))

import RedirectGuesser (bestChecked, buildRuleIndex, checkBatch, destination, emittedPattern, parseRuleLine, proposals, rejections, reviewChecked, Checked,
                        Evidence(..), Origin(ruleFile, ruleLine, ruleSource, spelling), RedirectMatch(Ambiguous, Missing, Unique),
                        RequestPattern(ExactRequest, PdfPrefix), RuleLine(Active), Source(Pattern))
import Utils (replaceChecked)

import qualified Config.Misc as C (root)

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
reviewRow :: String -> Checked -> Value
reviewRow err outcome = case reviewChecked outcome of
  Missing -> row "missing" []
  Unique a -> row "unique" [a]
  Ambiguous a b rest -> row "ambiguous" (a:b:rest)
  where
    row :: String -> [(String,NonEmpty Evidence)] -> Value
    row kind candidates = object $ ["request" .= err, "match" .= kind,
      "candidates" .= [object ["target" .= target, "evidence" .= fmap why reasons] | (target,reasons) <- candidates]] ++
      ["rejected" .= [object ["target" .= target,"reason" .= reason] | (target,reason) <- rejections outcome]
       | not (null (rejections outcome))]
    why Basename = object ["kind" .= ("basename" :: String)]
    why (ExactRule o) = rule "exact" o []
    why (NormalizedRule o) = rule "normalized" o []
    why (PatternHint o) = rule "pattern" o []
    why (NearbyRule distance o) = rule "fuzzy" o ["distance" .= distance]
    rule kind o fields = object (["kind" .= (kind :: String), "rule" .= spelling o,
      "file" .= ruleFile o, "line" .= ruleLine o] ++ fields ++
      ["pattern" .= True | Pattern _ <- [ruleSource o]])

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

     let rows = [(file,n,line) | (file,contents) <- [("move.conf",one),("broken.conf",two)]
                              , (n,line) <- zip [1..] (lines contents)]
         existingLines = S.fromList [strip line | (_,_,line) <- rows]
         normalize = filter (`notElem` ("~^.*?+[]\"" :: String))
         redirects = [r | (file,n,line) <- rows, Active r <- [parseRuleLine file n line]
                        , destination r `notElem` ["/404","404"]]
     index <- evaluate $ force $ buildRuleIndex normalize files redirects
     workers <- getNumCapabilities
     let rawMatches = [(err,proposals index err) | err <- errors] `using` parBuffer (4 * workers) rdeepseq
         checked = checkBatch index rawMatches
     if review
       then mapM_ BL.putStrLn [encode (reviewRow err outcome) | (err,outcome) <- checked]
       else do
         -- Keep placeholders for genuinely missing requests. Suppress a
         -- request entirely when the only suggestions would cause a loop.
         let results = [(err,m) | (err,outcome) <- checked, let m = bestChecked outcome,
                                  isJust m || null (rejections outcome)]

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
mkPattern err = case emittedPattern err of
  PdfPrefix path -> escapeRegex (take (length path - length (".pdf" :: String)) path) ++ "\\.pdf.*$"
  ExactRequest path -> escapeRegex path ++ "$"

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

