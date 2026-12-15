{-# LANGUAGE OverloadedStrings #-}
module Utils where

import Control.Monad (when, forM, foldM)
import Data.Char (isSpace, toLower)
import Data.List (foldl', group, intercalate, sort, sortOn, isInfixOf, isPrefixOf, isSuffixOf, tails)
import Data.Data (Data, gmapT, cast)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Map as M (keys, lookup, filter, fromListWith, empty, fromList, insert, map, Map)
import qualified Data.Set as S (empty, fromList, member, notMember, insert, Set)
import Data.Text.IO as TIO (readFile, writeFile, hPutStr)
import Network.URI (URI, isURI, uriFragment, parseURIReference, uriAuthority, uriPath, uriRegName, parseURI, uriScheme, uriAuthority, uriPath, uriRegName, isURIReference, isRelativeReference, uriToString, escapeURIString, isUnescapedInURI)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile, listDirectory, getModificationTime, doesDirectoryExist, getFileSize)
import System.FilePath (takeDirectory, (</>))
import Network.HTTP (urlEncode)
import Text.Read (readMaybe)
import GHC.Stack (HasCallStack)
import System.IO (stderr)
import System.IO.Temp (emptySystemTempFile)
import Text.Show.Pretty (ppShow)
import qualified Data.Text as T (chunksOf, compareLength, intercalate, uncons, all, map, Text, concat, pack, unpack, isInfixOf, isPrefixOf, isSuffixOf, replace, head, append, reverse, takeWhile, strip, dropWhile, elem, dropAround, dropWhileEnd, init, last, length, null, stripPrefix, stripSuffix, tail, take, span, takeWhileEnd, breakOnEnd, dropEnd, cons)
import System.Exit (ExitCode(ExitFailure))
import qualified Data.ByteString.Lazy as BL (ByteString, toStrict)
import qualified Data.Text.Encoding as TE (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Data.FileStore.Utils (runShellCommand)
import Control.DeepSeq (deepseq, NFData)

import Data.Time.Format (parseTimeM, defaultTimeLocale)
import Data.Time.Calendar (Day, diffDays)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)

import Text.Regex (mkRegex, Regex, compileTemplate, subRegexTemplate, matchTestT) -- WARNING: for Unicode support, this needs to be 'regex-compat-tdfa' package, otherwise, the search-and-replaces will go badly awry!
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newEmptyMVar, newMVar, putMVar, readMVar)
import Control.Exception (catch, evaluate, onException, throwIO, try, ErrorCall(ErrorCall), SomeException)
import Data.IORef (IORef, newIORef, readIORef, writeIORef, atomicModifyIORef')
import System.IO.Unsafe (unsafePerformIO)

import Text.Pandoc (def, nullAttr, nullMeta, runPure, Extensions, disableExtension, Extension(Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists),
                    writerColumns, writePlain, Block(Div, Plain, RawBlock), Pandoc(Pandoc), Inline(..), MathType(InlineMath), Block(Para), readerExtensions, writerExtensions, readHtml, writeMarkdown, pandocExtensions, WriterOptions, Extension(Ext_shortcut_reference_links), enableExtension, Attr, Format(..), writeHtml5String)
import Text.Pandoc.Walk (walk)
import Text.HTML.TagSoup (Tag(..), parseTags, innerText)
import Unique (isUniqueList)

import System.Random (randomRIO)
import qualified Data.Vector.Mutable as MV (length, swap)
import qualified Data.Vector as V (freeze, fromList, thaw, toList)

import qualified Debug.Trace as DT (trace)

import qualified Data.Map.Strict as Map (Map, delete, empty, fromList, insert, lookup, size)

-- Helper function to create a map from size to its percentile rank (0–100)
-- Takes the list of all positive sizes found.
calculateSizeToPercentileMap :: [Int] -> M.Map Int Int
calculateSizeToPercentileMap [] = M.empty
calculateSizeToPercentileMap positiveSizes =
    let n = length positiveSizes
    in case n of
        0 -> M.empty
        1 -> M.fromList [(head positiveSizes, 100)] -- Only value is 100th percentile
        _ ->
            let sortedSizes = sort positiveSizes
                -- Create pairs of (value, 0-based rank), handling duplicates correctly for lookup
                -- Example: [50, 100, 100, 150] -> [(50,0), (100,1), (100,2), (150,3)]
                rankedSizes = zip sortedSizes [(0::Int)..]
                -- Create a map from each unique value to its *highest* rank
                -- Example: Map { 50 => 0, 100 => 2, 150 => 3 }
                rankMap = M.fromList rankedSizes
                -- Pre-calculate denominator
                n_minus_1 = fromIntegral (n - 1) :: Double
                -- Function to calculate percentile from rank
                calculatePerc rank = round $ (fromIntegral rank / n_minus_1) * 100.0
            -- Create the final map by applying calculation to each rank in the rankMap
            in M.map calculatePerc rankMap

-- | Calculates the percentile rank (0–100) for each positive integer in a list.
--   Non-positive values (< 1) are ignored.
--
--   The order of the returned percentiles corresponds to the order of the
--   original positive values in the input list.
--   Percentile is calculated as: round( (rank / (count − 1)) ⋅ 100 )
--   where 'rank' is the 0-based index in the sorted list (using the highest
--   rank for duplicate values), and 'count' is the total number of positive values.
--
--   Returns an empty list if there are no positive values.
--   Returns [100] if there is exactly one positive value.
calculatePercentilesFromWholeNumbers :: [Int] -> [Int]
calculatePercentilesFromWholeNumbers [] = []
calculatePercentilesFromWholeNumbers fileSizes =
    let -- 1. Filter out non-positive values
        positiveSizes = filter (> 0) fileSizes
        -- 2. Get the count of positive values
        n = length positiveSizes
    in case n of
        -- 3. Handle edge cases
        0 -> [] -- No positive values, result is empty
        1 -> [100] -- Only one value, it's the 100th percentile by definition here
        _ -> -- 4. Main calculation for n > 1
            let -- a. Sort the positive values to determine ranks
                sortedSizes = sort positiveSizes

                -- b. Create pairs of (value, 0-based rank/index)
                -- Example: [50, 100, 150, 200, 200] -> [(50,0), (100,1), (150,2), (200,3), (200,4)]
                rankedSizes = zip sortedSizes [(0::Int)..]

                -- c. Create a map from each unique value to its *highest* rank.
                --    `Map.fromList` handles duplicates by keeping the last entry for a given key.
                -- Example: Map.fromList [(50,0), (100,1), (150,2), (200,3), (200,4)]
                --       -> Map { 50 => 0, 100 => 1, 150 => 2, 200 => 4 }
                rankMap = Map.fromList rankedSizes

                -- d. Pre-calculate the denominator for percentile calculation (as Double)
                --    Using n-1 ensures the smallest value gets 0 and the largest gets 100.
                n_minus_1 = fromIntegral (n - 1) :: Double

                -- e. Function to calculate percentile for a single size using the rank map
                calculatePerc size =
                    -- Look up the highest rank for this size
                    case Map.lookup size rankMap of
                        -- This should ideally not happen if size came from positiveSizes
                        Nothing -> error $ "Utils.calculatePercentilesFromWholeNumbers: Internal error: size " ++ show size ++ " not found in rank map."
                        Just rank ->
                            -- Calculate percentile: (rank / (n-1)) * 100, then round
                            round $ (fromIntegral rank / n_minus_1) * 100.0

            -- f. Map the calculation function over the *original* filtered list
            --    to preserve the order corresponding to the input.
            in map calculatePerc positiveSizes

safeGetFileSize :: FilePath -> IO Integer
safeGetFileSize ""   = error "Utils.safeGetFileSize: passed empty string."
safeGetFileSize path = do
    result <- try (getFileSize path) :: IO (Either SomeException Integer)
    case result of
        Left _  -> return 0
        Right size -> return size

getDirectoryContentsSizeRecursive :: FilePath -> IO Integer
getDirectoryContentsSizeRecursive "" = error "Utils.getDirectoryContentsSizeRecursive: passed empty string."
getDirectoryContentsSizeRecursive dirPath = do
    isDir <- doesDirectoryExist dirPath
    if not isDir then
        return 0
    else do
        listResult <- try (listDirectory dirPath) :: IO (Either SomeException [FilePath])
        case listResult of
            Left _ -> return 0
            Right entries -> do
                let fullPaths = map (dirPath </>) entries
                foldM processEntry 0 fullPaths
  where
    processEntry :: Integer -> FilePath -> IO Integer
    processEntry currentTotal entryPath = do
        isFile <- doesFileExist entryPath
        if isFile then do
            fileSize <- safeGetFileSize entryPath
            return (currentTotal + fileSize)
        else do
            isDirectory <- doesDirectoryExist entryPath
            if isDirectory then do
                subDirSize <- getDirectoryContentsSizeRecursive entryPath
                return (currentTotal + subDirSize)
            else
                return currentTotal

-- Write only when changed, to reduce sync overhead; creates parent directories as necessary; writes
-- to a temp file in /tmp/ (at a specified template name), and does an atomic rename to the final file.
writeUpdatedFile :: String -> FilePath -> T.Text -> IO ()
writeUpdatedFile template target contentsNew
 | "" == contentsNew = error $ "Utils.writeUpdatedFiles: empty argument passed; this should never happen! Arguments were: " ++ show (template, target, contentsNew)
 | otherwise = writeUpdatedFileOrEmpty template target contentsNew

-- As `writeUpdatedFile`, for the rare file which may legitimately be written empty (an emptied GTX database);
-- everything else goes through `writeUpdatedFile`, where empty contents mean that the generator failed.
writeUpdatedFileOrEmpty :: String -> FilePath -> T.Text -> IO ()
writeUpdatedFileOrEmpty template target contentsNew
 | "" == template || "" == target = error $ "Utils.writeUpdatedFiles: empty argument passed; this should never happen! Arguments were: " ++ show (template, target, T.take 100 contentsNew)
 | otherwise =
  do existsOld <- doesFileExist target
     if not existsOld then do
       createDirectoryIfMissing True (takeDirectory target)
       TIO.writeFile target contentsNew
       else do contentsOld <- TIO.readFile target
               when (contentsNew /= contentsOld) $ do tempPath <- emptySystemTempFile ("hakyll-"++template)
                                                      TIO.writeFile tempPath contentsNew
                                                      renameFile tempPath target

-- NOTE: the string helpers below are all on `Text` (#24). `String` survives only at library boundaries (file paths, `Network.URI`,
-- shell arguments, Hakyll, TagSoup, CLI arguments): convert there, at the call, rather than adding `String` twins of these.

-- Run an expensive, side-effecting action at most once per key per process: the 1st caller for a key runs it; concurrent &
-- later callers for that key block until it finishes & share its result. (A plain cache checked before the action would
-- let N simultaneous callers all miss & all run it.) If the action throws, the key is forgotten & its waiters retry.
-- Used by `LinkMetadata.annotateLink`: a link missing from the metadata read at startup is seen once per page that uses
-- it, and each sighting used to re-scrape it (network + LLM calls) & append another record to auto.gtx.
type OncePerRun k v = MVar (Map.Map k (MVar (Maybe v)))

newOncePerRun :: IO (OncePerRun k v)
newOncePerRun = newMVar Map.empty

oncePerRun :: Ord k => OncePerRun k v -> k -> IO v -> IO v
oncePerRun table key action = do
  claim <- modifyMVar table $ \m -> case Map.lookup key m of
             Just slot -> return (m, Left slot)
             Nothing   -> do slot <- newEmptyMVar
                             return (Map.insert key slot m, Right slot)
  case claim of
    Left slot  -> readMVar slot >>= maybe (oncePerRun table key action) return
    Right slot -> do result <- action `onException` (modifyMVar_ table (return . Map.delete key) >> putMVar slot Nothing)
                     putMVar slot (Just result)
                     return result

-- Strip leading/trailing whitespace *and hyphens* (so this is not `T.strip`).
trim :: T.Text -> T.Text
trim = T.dropAround (\c -> isSpace c || c == '-')

-- Strip whitespace & non-breaking spaces written as the entity `&nbsp;` from both ends, eg. of a title pasted from a web page:
-- > trimNbsp "Does Empirical Finance Replicate?&nbsp;" → "Does Empirical Finance Replicate?"
-- (A literal U+00A0 is whitespace already; inner `&nbsp;`s are deliberate & left alone.)
trimNbsp :: T.Text -> T.Text
trimNbsp t = let s  = T.strip t
                 s' = maybe s T.strip (T.stripSuffix "&nbsp;" s)
                 p  = maybe s' T.strip (T.stripPrefix "&nbsp;" s')
             in if p == s then s else trimNbsp p

-- `show` to `Text`, for building messages.
tshow :: Show a => a -> T.Text
tshow = T.pack . show -- OK: `show` produces a `String`

-- The 3 commonest library boundaries which only take `String`, so that callers stay in `Text`:
-- run a program (in the current directory, with the current environment) with `Text` arguments;
runShell :: FilePath -> [T.Text] -> IO (ExitCode, BL.ByteString, BL.ByteString)
runShell = runShellEnv Nothing
runShellEnv :: Maybe [(String, String)] -> FilePath -> [T.Text] -> IO (ExitCode, BL.ByteString, BL.ByteString)
runShellEnv env command = runShellCommand "./" env command . map T.unpack -- OK: process arguments are `String`
-- `Text.Read.readMaybe`;
readMaybeT :: Read a => T.Text -> Maybe a
readMaybeT = readMaybe . T.unpack -- OK: `Read` parses a `String`
-- & `Network.HTTP.urlEncode`, percent-encoding a whole URL into 1 path/query component.
urlEncodeT :: T.Text -> T.Text
urlEncodeT = T.pack . urlEncode . T.unpack -- OK: `urlEncode` is a `String` library function

-- `error` with a `Text` message (which is what most messages are assembled from: URLs, titles, `tshow`n values).
errorT :: HasCallStack => T.Text -> a
errorT = error . T.unpack -- OK: `error` takes a `String`

-- `Text.Show.Pretty.ppShow` to `Text`: a large value laid out over several lines, for a message.
tshowPretty :: Show a => a -> T.Text
tshowPretty = T.pack . ppShow -- OK: `ppShow` is a `String` library function

simplifiedHtmlToString :: T.Text -> T.Text
simplifiedHtmlToString = T.strip . simplifiedDoc . toPandoc


simplifiedString :: T.Text -> T.Text
simplifiedString s = trim $ -- NOTE: 'simplified' will return a trailing newline, which is unhelpful when rendering titles.
                     simplified $ Para [Str s]

simplified :: Block -> T.Text
simplified i = simplifiedDoc (Pandoc nullMeta [i])

simplifiedDoc :: Pandoc -> T.Text
simplifiedDoc p = let md = runPure $ writePlain def{writerColumns=100000} p in
                         case md of
                           Left _ -> error $ "Failed to render: " ++ show md
                           Right md' -> md'

toMarkdownFromHTML :: T.Text -> T.Text
toMarkdownFromHTML abst = let clean = runPure $ do
                                   pandoc <- readHtml def{readerExtensions=pandocExtensions} abst
                                   let pandoc' = parseRawAllClean pandoc
                                   writeMarkdown def{writerExtensions = pandocExtensions, writerColumns=100000} pandoc'
                             in case clean of
                                  Left e -> errorT $ tshowPretty e <> ": " <> abst
                                  Right output -> output

simplifiedHTMLString :: T.Text -> T.Text
simplifiedHTMLString arg = trim $ simplified $ parseRawBlock nullAttr (RawBlock (Text.Pandoc.Format "html") arg)

-- Native metadata can mix rich HTML with literal angle-bracket URLs. Only
-- flatten complete HTML: the raw-block guard would otherwise discard the whole
-- value. For ambiguous fragments, preserve their text (including angle brackets)
-- and decode entities once; the caller still must escape the resulting value.
plainHTMLMetadata :: T.Text -> T.Text
plainHTMLMetadata = preserveHTMLMetadata simplifiedHTMLString

-- Apply the same preservation rule to other native metadata renderers (eg.
-- Unicode-styled Markdown) without changing their handling of complete markup.
preserveHTMLMetadata :: (T.Text -> T.Text) -> T.Text -> T.Text
preserveHTMLMetadata render html
  | balancedHTMLFragment html = render html
  | otherwise = innerText $ parseTags $ T.replace "<" "&lt;" html

-- HACK: this is a workaround for an edge-case: Pandoc reads complex tables as 'grid tables', which then, when written using the default writer options, will break elements arbitrarily at newlines (breaking links in particular). We set the column width *so* wide that it should never need to break, and also enable 'reference links' to shield links by sticking their definition 'outside' the table. See <https://github.com/jgm/pandoc/issues/7641>.
-- This also gives us somewhat cleaner HTML by making Pandoc not insert '\n'.
safeHtmlWriterOptions :: Text.Pandoc.WriterOptions
safeHtmlWriterOptions = def{writerColumns = 9999, writerExtensions = enableExtension Ext_shortcut_reference_links pandocExtensions}

-- write an Inline to a HTML string fragment; strip the `<p></p>` Pandoc wrapper
-- > toHTML $ Span nullAttr [Str "foo"]
-- → "<span>foo</span>"
-- > toHTML $ Str "foo"
-- → "foo"
toHTML :: Inline -> T.Text
toHTML il = let clean = runPure $ do
                                   md <- writeHtml5String def (Pandoc nullMeta [Para [il]])
                                   return $ sed "^<span>(.*)</span>$" "\\1" $ sed "^<p>(.*)</p>$" "\\1" $ T.replace "\n" " " md
                             in case clean of
                                  Left e -> error $ ppShow e ++ ": " ++ show il
                                  Right output -> output

toPandoc :: T.Text -> Pandoc
toPandoc abst = let clean = runPure $ readHtml def{readerExtensions=pandocExtensions} abst
                 in case clean of
                      Left e -> errorT $ tshowPretty e <> ": " <> abst
                      Right output -> output


-- | The Markdown dialect of Gwern.net: Pandoc's Markdown, minus the extensions which no page uses (checked 2026-12-12: disabling
-- any of them changes the parse of none of the 1,324 pages). A syntax nobody uses deliberately can only be triggered by
-- accident, silently changing how a page parses: eg. a paragraph starting with '| ' (line block), a line followed by ': …'
-- (definition list), a list item starting '(@)' (example list), or a `\\newcommand` (LaTeX macro).
-- Every Markdown reader should use this, and so should every Markdown *writer* whose output we read back (generated blog &
-- directory pages), so that it never emits a syntax (eg. a grid table) which the reader would then not understand.
-- To start using one of these syntaxes, delete it here.
markdownExtensions :: Extensions
markdownExtensions = foldr disableExtension pandocExtensions [Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists]

-- | `Text.Pandoc.Generic.topDown` (ie. `everywhere' (mkT f)`), specialized to a rewrite of block lists, which does not descend
-- into `Text`. The generic traversal visits *every* node of the document, and `Data.Text`'s `Data` instance presents a `Text`
-- as a `String`, so `topDown` unpacked, visited character by character, & repacked every string in every document:
-- ~400 million visits per site build, ~10% of its CPU time. No `[Block]` can be inside a `Text`, so skipping them changes nothing.
-- (NOTE: not equivalent to `walk f`, which is bottom-up & sees each list once; `topDown` applies `f` to every *tail* of every list.)
topDownBlocks :: ([Block] -> [Block]) -> Pandoc -> Pandoc
topDownBlocks f = go
  where go :: Data a => a -> a
        go x | isText x  = x
             | otherwise = gmapT go (rewrite x)
        rewrite :: Data a => a -> a
        rewrite x = fromMaybe x (cast x >>= cast . f)
        isText :: Data a => a -> Bool
        isText x = isJust (cast x :: Maybe T.Text)

parseRawAllClean :: Pandoc -> Pandoc
parseRawAllClean = topDownBlocks cleanUpDivsEmpty .
                   walk cleanUpSpans .
                   walk (parseRawBlock nullAttr)

-- parse raw blocks and inlines too
parseRawAllCleanAndInline :: Pandoc -> Pandoc
parseRawAllCleanAndInline = topDownBlocks cleanUpDivsEmpty .
                   walk cleanUpSpans .
                   walk (parseRawBlock nullAttr) .
                   walk (parseRawInline nullAttr)

-- HTML void elements have no closing tag (including when TagSoup sees XHTML syntax).
isHTMLVoidTag :: T.Text -> Bool
isHTMLVoidTag name = T.map toLower name `elem`
  ["area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"]

-- Add the paragraph required by annotation styling only to bare inline content.
-- Classify tags without reserializing: poem indentation, attributes, entities,
-- and other raw source bytes must survive unchanged. Check the whole fragment,
-- since an inline introduction can precede a block. This conservative list
-- includes block containers and list/table children; it is not an HTML validator.
wrapInlineHTMLInParagraph :: T.Text -> T.Text
wrapInlineHTMLInParagraph html
  | T.all isSpace html || containsHTMLBlockElement html = html
  | otherwise = "<p>" <> html <> "</p>"

containsHTMLBlockElement :: T.Text -> Bool
containsHTMLBlockElement = any blockElement . parseTags
  where
    blockElement (TagOpen name _) = T.map toLower name `elem`
      [ "address", "article", "aside", "blockquote", "caption", "col", "colgroup"
      , "dd", "details", "dialog", "div", "dl", "dt", "fieldset", "figcaption"
      , "figure", "footer", "form", "h1", "h2", "h3", "h4", "h5", "h6"
      , "header", "hgroup", "hr", "li", "main", "menu", "nav", "ol", "p", "pre"
      , "search", "section", "summary", "table", "tbody", "td", "tfoot", "th", "thead", "tr", "ul"
      ]
    blockElement _ = False

-- Markdown's HTML extension can split one HTML element across several RawBlock or
-- RawInline nodes. Reading an opening tag in isolation lets Pandoc close it early:
-- <figure> becomes an empty Figure, followed later by an orphan </figure>. Preserve
-- partial fragments so the writer can join them around the intervening AST nodes.
-- This is deliberately conservative: leave optional-end-tag HTML raw as well.
balancedHTMLFragment :: T.Text -> Bool
balancedHTMLFragment = balanced [] . parseTags
  where
    balanced [] [] = True
    balanced _  [] = False
    balanced stack (TagOpen name _ : tags)
      | isHTMLVoidTag name || T.take 1 name `elem` ["!", "?"] = balanced stack tags
      | otherwise = balanced (T.map toLower name : stack) tags
    -- TagSoup represents XHTML <br> as an open/close pair.
    balanced stack (TagClose close : tags)
      | isHTMLVoidTag close = balanced stack tags
    balanced (name : stack) (TagClose close : tags)
      | name == T.map toLower close = balanced stack tags
    balanced _ (TagClose _ : _) = False
    balanced stack (_ : tags) = balanced stack tags

-- Keep the site's paragraph wrappers (including captions and table cells), but
-- do not nest <p>inside an explicit raw HTML paragraph. Markdown puts the
-- contents of those split raw <p>wrappers in Plain blocks too.
wrapInParagraphs :: Pandoc -> Pandoc
wrapInParagraphs = walk wrapBlocks
  where
    wrapBlocks :: [Block] -> [Block]
    wrapBlocks = go (0 :: Int)
    go _ [] = []
    go depth (block@(RawBlock (Format "html") html) : blocks) =
      block : go (foldl paragraphDepth depth (parseTags html)) blocks
    go depth (Plain inlines : blocks)
      | depth == 0 = promoteRawBlocks Para inlines ++ go depth blocks
    go depth (Para inlines : blocks)
      | depth == 0 = promoteRawBlocks Para inlines ++ go depth blocks
    go depth (block : blocks) = block : go depth blocks
    paragraphDepth depth (TagOpen name _)
      | T.map toLower name == ("p" :: T.Text) = depth + 1
    paragraphDepth depth (TagClose name)
      | T.map toLower name == ("p" :: T.Text) = max 0 (depth - 1)
    paragraphDepth depth _ = depth

    -- Raw-inline syntax (`<figure>...</figure>`{=HTML}) does not make a flow
    -- element legal inside <p>. Promote only complete direct fragments, without
    -- parsing/re-serializing their audio/video elements or crossing inline
    -- formatting boundaries. Split any surrounding prose into sibling paragraphs.
    promoteRawBlocks constructor inlines
      | not (all completeRawHTML inlines) = [constructor inlines]
      | otherwise = case break isRawBlock inlines of
          (_, []) -> [constructor inlines]
          (before, RawInline format html : after) ->
            paragraph before ++ [RawBlock format html] ++
            if all inlineSpace after then [] else promoteRawBlocks constructor after
          _ -> error "Utils.wrapInParagraphs: expected RawInline after isRawBlock"
      where
        paragraph [] = []
        paragraph xs | all inlineSpace xs = []
                     | otherwise = [constructor xs]
        inlineSpace Space = True
        inlineSpace SoftBreak = True
        inlineSpace LineBreak = True
        inlineSpace _ = False
    completeRawHTML (RawInline (Format format) html)
      | T.map toLower format == "html" = balancedHTMLFragment html
    completeRawHTML _ = True
    isRawBlock (RawInline (Format format) html) =
      T.map toLower format == "html" &&
      containsHTMLBlockElement html && balancedHTMLFragment html
    isRawBlock _ = False

-- WARNING: this is deliberately `readHtml`, even though that will erase some forms of HTML constructs when Pandoc reads it,
-- because `readMarkdown`, while more permissive in that respect, results in *other* forms of breakage, apparently linked to lingering Raw* blocks
-- which then disable most downstream rewrites (eg. if you switch, the inflation-adjustments will all spontaneously stop working).
parseRawBlock :: Attr -> Block -> Block
parseRawBlock attr x@(RawBlock (Format "html") h)
  | not (balancedHTMLFragment h) = x
  | otherwise = let pandoc = runPure $ readHtml def{readerExtensions = pandocExtensions} h in
                                          case pandoc of
                                            Left e -> error (show x ++ " : " ++ show e)
                                            Right (Pandoc _ blocks) -> Div attr blocks
parseRawBlock _ x = x

-- WARNING: appears to break some instances of inline HTML, especially subsup instances. I was unable to debug why. Be careful!
parseRawInline :: Attr -> Inline -> Inline
parseRawInline attr x@(RawInline (Format "html") h)
  | not (balancedHTMLFragment h) = x
  | otherwise = let pandoc = runPure $ readHtml def{readerExtensions = pandocExtensions} h in
                                          case pandoc of
                                            Left e -> error (show x ++ " : " ++ show e)
                                            Right (Pandoc _ [Para inlines]) -> Span attr inlines
                                            Right (Pandoc _ [Plain inlines]) -> Span attr inlines
                                            Right (Pandoc _ inlines) -> Span attr (extractAndFlattenInlines inlines)
parseRawInline _ x = x
extractAndFlattenInlines :: [Block] -> [Inline]
extractAndFlattenInlines [RawBlock (Format "html") x]  = [RawInline (Format "html") x]
extractAndFlattenInlines x = error ("extractAndFlattenInlines: hit a RawBlock which couldn't be parsed? : " ++ show x)

-- we probably want to remove the link-auto-skipped Spans if we are not actively debugging, because they inflate the markup & browser DOM.
-- We can't just remove the Span using a 'Inline -> Inline' walk, because a Span is an Inline with an [Inline] payload, so if we just remove the Span wrapper, it is a type error: we've actually done 'Inline -> [Inline]'.
-- Block elements always have [Inline] (or [[Inline]]) and not Inline arguments if they have Inline at all; likewise, Inline element also have only [Inline] arguments.
-- So, every instance of a Span *must* be inside an [Inline]. Therefore, we can walk an [Inline], and remove the wrapper, and then before++payload++after :: [Inline] and it typechecks and doesn't change the shape.
--
-- > cleanUpSpans [Str "foo", Span ("",["link-auto-skipped"],[]) [Str "Bar", Emph [Str "Baz"]], Str "Quux"]
--                               [Str "foo",                                     Str "Bar", Emph [Str "Baz"],  Str "Quux"]
-- > walk cleanUpSpans $ Pandoc nullMeta [Para [Str "foo", Span ("",["link-auto-skipped"],[]) [Str "Bar", Emph [Str "Baz"]], Str "Quux"]]
-- Pandoc (Meta {unMeta = fromList []}) [Para [Str "foo",Str "Bar",Emph [Str "Baz"],Str "Quux"]]
--
-- NOTE: might need to generalize this to clean up other Span crud?
cleanUpSpans :: [Inline] -> [Inline]
cleanUpSpans [] = []
cleanUpSpans   (Span ("",[],[]) payload : rest)                             = payload ++ rest
cleanUpSpans x@(Span (_,[],_) _ : _)                                        = x
cleanUpSpans   (Span (_,["link-auto-skipped"],_) payload : rest)            = payload ++ rest
cleanUpSpans   (Span (_,["link-auto-first", "link-auto"],_) payload : rest) = payload ++ rest
cleanUpSpans   (Span (a,classes,b) c : rest) = let classes' = filter (\cl -> cl `notElem` ["link-auto","link-auto-first","link-auto-skipped"]) classes in
                                                                              Span (a,classes',b) c : rest
cleanUpSpans (x@Link{} : rest) =  removeClass "link-auto" x : cleanUpSpans rest
cleanUpSpans (r:rest) = r : cleanUpSpans rest

cleanUpDivsEmpty :: [Block] -> [Block]
cleanUpDivsEmpty [] = []
cleanUpDivsEmpty (Div ("",[],[]) payload : rest) = payload ++ rest
cleanUpDivsEmpty (r:rest) = r : cleanUpDivsEmpty rest -- if it is not a nullAttr, then it is important and carrying a class like "abstract" or something, and must be preserved.

-- convert a LaTeX expression to Unicode/HTML/CSS by an OA API script.
-- > Text.Pandoc.Walk.walkM inlineMath2Text [Math InlineMath "a + b = c"]
-- [RawInline (Format "html") "<em>a</em> + <em>b</em> = <em>c</em>"]
inlineMath2Text :: Inline -> IO Inline
inlineMath2Text x@(Math InlineMath a) =
  do (status,_,mb) <- runShell "python3" ["static/build/latex2unicode.py", a]
     let mb' = outputText mb -- NOTE: not trimmed: the script preserves the expression's own leading/trailing whitespace, which separates it from the surrounding text
     case status of
       ExitFailure err -> printGreen (T.intercalate " : " [a, mb', tshowPretty status, tshowPretty err, tshowPretty mb']) >> printRed "latex2unicode.py failed!" >> return x
       _ -> return $ if mb' == a then x else RawInline (Format "html") mb'
inlineMath2Text x = return x

flattenLinksInInlines :: [Inline] -> [Inline]
flattenLinksInInlines = map flattenLinks
  where flattenLinks :: Inline -> Inline
        flattenLinks x@Link{} = Str (inlinesToText [x])
        flattenLinks x = x

-- | Convert a list of inlines into a string.
inlinesToText :: [Inline] -> T.Text
inlinesToText = -- HACK: dealing with RawInline pairs like [RawInline "<sup>", Text "th", RawInline "</sup>"] is a PITA to do properly (have to process to HTML and then back into AST), so we'll just handle special cases for now...
  deleteMany ["<sup>", "</sup>", "<sub>","</sub>", "<em>", "</em>", "%3Cem%3", "%3C/em%3E", "<strong>", "</strong>", "%3Cstrong%3", "%3C/strong%3E"] .
                T.concat . map go
  where go x = case x of
               -- reached the literal T.Text:
               Str s    -> s
               -- strip & recurse on the [Inline]:
               Emph        x' -> inlinesToText x'
               Underline   x' -> inlinesToText x'
               Strong      x' -> inlinesToText x'
               Strikeout   x' -> inlinesToText x'
               Superscript x' -> inlinesToText x'
               Subscript   x' -> inlinesToText x'
               SmallCaps   x' -> inlinesToText x'
               -- throw away attributes and recurse on the [Inline]:
               Span _      x' -> inlinesToText x' -- eg. [foo]{.smallcaps} -> foo
               Quoted _    x' -> inlinesToText x'
               Cite _      x' -> inlinesToText x'
               Link _   x' _  -> inlinesToText x'
               Image _  x' _  -> inlinesToText x'
               -- throw away attributes, return the literal T.Text:
               Math _      x' -> x'
               RawInline _ x' -> x'
               Code _      x' -> x'
               -- fall through with a blank:
               _        -> " "::T.Text

-- Add or remove a class to a Link or Span; this is a null op if the class is already present or it is not a Link/Span.
addClass :: T.Text -> Inline -> Inline
addClass clss x@(Code  (i, clsses, ks) code)        = if clss `elem` clsses then x else Code  (i, clss:clsses, ks) code
addClass clss x@(Image (i, clsses, ks) s (url, tt)) = if clss `elem` clsses then x else Image (i, clss:clsses, ks) s (url, tt)
addClass clss x@(Link  (i, clsses, ks) s (url, tt)) = if clss `elem` clsses then x else Link  (i, clss:clsses, ks) s (url, tt)
addClass clss x@(Span  (i, clsses, ks) s)           = if clss `elem` clsses then x else Span  (i, clss:clsses, ks) s
addClass clss x = error $ "Utils.addClass: attempted to add a class of an Inline where that makes no sense? " ++ show clss ++ " : " ++ show x
removeClass :: T.Text -> Inline -> Inline
removeClass clss x@(Code  (i, clsses, ks) code)        = if clss `notElem` clsses then x else Code  (i, filter (/=clss) clsses, ks) code
removeClass clss x@(Image (i, clsses, ks) s (url, tt)) = if clss `notElem` clsses then x else Image (i, filter (/=clss) clsses, ks) s (url, tt)
removeClass clss x@(Link (i, clsses, ks) s (url, tt))  = if clss `notElem` clsses then x else Link  (i, filter (/=clss) clsses, ks) s (url, tt)
removeClass clss x@(Span (i, clsses, ks) s)            = if clss `notElem` clsses then x else Span  (i, filter (/=clss) clsses, ks) s
removeClass clss x = error $ "Utils.removeClass: attempted to remove a class of an Inline where that makes no sense? " ++ show clss ++ " : " ++ show x

hasClass :: T.Text -> Inline -> Bool
hasClass clss (Code  (_, clsses, _) _)   = clss `elem` clsses
hasClass clss (Image (_, clsses, _) _ _) = clss `elem` clsses
hasClass clss (Link (_, clsses, _) _ _)  = clss `elem` clsses
hasClass clss (Span (_, clsses, _) _)    = clss `elem` clsses
hasClass clss x = error $ "Utils.hasClass: attempted to check the class of an Inline where that makes no sense? " ++ show clss ++ " : " ++ show x

removeKey :: T.Text -> Inline -> Inline
removeKey key (Code  (i, cl, ks) code)        = Code  (i, cl, filter (\(k,_) -> k/=key) ks) code
removeKey key (Image (i, cl, ks) s (url, tt)) = Image (i, cl, filter (\(k,_) -> k/=key) ks) s (url, tt)
removeKey key (Link  (i, cl, ks) s (url, tt)) = Link  (i, cl, filter (\(k,_) -> k/=key) ks) s (url, tt)
removeKey key (Span  (i, cl, ks) s)           = Span  (i, cl, filter (\(k,_) -> k/=key) ks) s
removeKey key x = error $ "Utils.removeKey: attempted to remove a key from the key-value dict of an Inline where that makes no sense? " ++ show key ++ " : " ++ show x

-- The components of a '/'-separated path, as "System.FilePath" (POSIX) has them, but on `Text`: a local link or URL need not
-- be unpacked into a `String` & the result packed again to take one. (Compared with the `FilePath` functions on
-- generated path by test/MetadataFormatTest.hs.)
-- > pathDirectory "/doc/ai/index" → "/doc/ai"; "/index" → "/"; "index" → "."; "/doc/ai/" → "/doc/ai"
pathDirectory :: T.Text -> T.Text
pathDirectory path = let directory = T.dropWhileEnd (/='/') path
                         trimmed   = T.dropWhileEnd (=='/') directory
                     in if T.null directory then "." else if T.null trimmed then directory else trimmed

-- > pathFileName "/doc/ai/2020-foo.pdf" → "2020-foo.pdf"; "/doc/ai/" → ""
pathFileName :: T.Text -> T.Text
pathFileName = T.takeWhileEnd (/='/')

-- The file name without its last extension: > pathBaseName "/doc/ai/2020-foo.tar.gz" → "2020-foo.tar"; "/doc/.hidden" → ""
pathBaseName :: T.Text -> T.Text
pathBaseName path = let file = pathFileName path in
                      case T.breakOnEnd "." file of
                        ("", _)     -> file
                        (prefix, _) -> T.dropEnd 1 prefix

-- The last extension of the file name, with its dot: > pathExtension "/doc/ai/2020-foo.tar.gz" → ".gz"; "/doc.d/foo" → ""
pathExtension :: T.Text -> T.Text
pathExtension path = case T.breakOnEnd "." (pathFileName path) of
                       ("", _)        -> ""
                       (_, extension') -> T.cons '.' extension'

hasExtension :: T.Text -> T.Text -> Bool
hasExtension ext p = extension p == ext


extension :: T.Text -> T.Text
extension = maybe "" (pathExtension . uriPathT) . parseURIReferenceT

-- `Network.URI` is a `String` library. These are the places where a URL is unpacked for its parser & a component of the
-- answer packed again, so that callers stay in `Text`:
parseURIReferenceT :: T.Text -> Maybe URI
parseURIReferenceT = parseURIReference . T.unpack -- OK: `Network.URI` parses a `String`

uriPathT, uriFragmentT :: URI -> T.Text
uriPathT     = T.pack . uriPath     -- OK: a `Network.URI` component
uriFragmentT = T.pack . uriFragment -- OK: a `Network.URI` component

isURIT :: T.Text -> Bool
isURIT = isURI . T.unpack -- OK: `Network.URI` parses a `String`

-- The host name ('en.wikipedia.org'), if the URI has an authority.
uriHostT :: URI -> Maybe T.Text
uriHostT = fmap (T.pack . uriRegName) . uriAuthority -- OK: a `Network.URI` component

isLocal :: T.Text -> Bool
isLocal "" = error "Utils.isLocal: Invalid empty string used as link."
isLocal s = T.head s == '/'

-- throw a fatal error if any entry in a list fails a test; uses `NFData`/`deepseq` to guarantee that the test gets evaluated
-- and will kill as soon as possible.
ensure :: (Show a, NFData a) => String -> String -> (a -> Bool) -> [a] -> [a]
ensure location fString f xs = deepseq evaluatedList evaluatedList
  where
    evaluatedList = map (\i -> if f i then i
                               else error (location ++ ": failed property check '" ++ fString ++ "'; input was: " ++ show i)) xs

-- Check if a string is a plausible domain or subdomain
isDomain :: T.Text -> Bool
isDomain domain = case parseURI (T.unpack ("http://" <> domain)) of -- OK: `Network.URI` parses a `String`
    Just uri -> case uriAuthority uri of
        Just auth -> null (uriPath uri) && not (null (uriRegName auth))
        Nothing -> False
    Nothing -> False

-- Check if a string is a valid remote/external HTTP or HTTPS URL only. To check local paths, use `isURIReference`/`isURIReferenceT`. To check both, use `isURLAny`
isURL :: T.Text -> Bool
isURL "" = error "Utils.isURL: passed an empty string as a URL. This should never happen!"
isURL url = case parseURI (escapedURIString url) of
              Just uri -> let scheme = uriScheme uri in
                            scheme == "http:" || scheme == "https:"
              Nothing -> False

-- check local/external URLs; for weirdo protocols like IRC or email, we default to True.
isURLAny :: T.Text -> Bool
isURLAny "" = error "Utils.isURLAny: passed an empty string as a URL. This should never happen!"
isURLAny url
  | "irc://" `T.isPrefixOf` url || "mailto:" `T.isPrefixOf` url || '#' == T.last url = True
  | T.head url == '/' = isURILocal url
  | otherwise         = isURL url

-- check that a local URL like `/doc/foo.pdf` or `/essay` is a valid URI;
-- this is equivalent to checking for the mandatory root slash, and then `isURIReferenceT`.
isURILocal :: T.Text -> Bool
isURILocal "" = error "Utils.isURILocal: passed an empty string as a URL. This should never happen!"
isURILocal url = T.head url == '/' && isURIReference (escapeURIString isUnescapedInURI (escapedURIString url)) -- (escaped twice, as it always has been: `isURIReferenceT . escapeUnicode`)

isURIReferenceT :: T.Text -> Bool
isURIReferenceT = isURIReference . escapedURIString

isHostOrArchive :: T.Text -> T.Text -> Bool
isHostOrArchive domain url = let h = host url in
                                h == domain || ("/doc/www/"`T.append`domain) `T.isPrefixOf` url

-- enable printing of normal vs dangerous log messages to terminal stderr:
-- (Messages are `Text`, like what they report: build them with `<>` & `tshow`.)
green, red :: T.Text -> T.Text
green s = "\x1b[32m" <> s <> "\x1b[0m"
red   s = "\x1b[41m" <> s <> "\x1b[0m"

-- print normal progress messages to stderr in bold green:
putStrGreen, printGreen :: T.Text -> IO ()
putStrGreen s = putStrStdErr $ green s
printGreen  s = putStrGreen (s <> "\n")

-- print danger or error messages to stderr in red background:
putStrRed, printRed :: T.Text -> IO ()
putStrRed s = do atomicModifyIORef' redMessages (\n -> (n+1, ()))
                 when (T.compareLength s 2048 == GT) $ printRed "Warning: following error message was extremely long & truncated at 2048 characters!"
                 putStrStdErr $ red $ T.take 2048 s
printRed s = putStrRed (s <> "\n")
-- How many red messages this process has printed so far. The test suites report problems by printing them in red & carrying
-- on, so a test runner compares this before & after to turn that into an exit status (`Test.exitIfRed`).
redMessages :: IORef Int
redMessages = unsafePerformIO (newIORef 0)
{-# NOINLINE redMessages #-}
redMessageCount :: IO Int
redMessageCount = readIORef redMessages
-- special-case: the error message, then useful values:
printRed' :: T.Text -> T.Text -> IO ()
printRed' e l = putStrRed e >> printGreen l

-- Print a green warning from pure code, then return the supplied value unchanged.
-- This is intended for trace-like authoring diagnostics/messages.
printGreenIO :: T.Text -> a -> a
printGreenIO msg x = unsafePerformIO (printGreen msg >> return x)
{-# NOINLINE printGreenIO #-}

putStrStdErr :: T.Text -> IO ()
putStrStdErr = TIO.hPutStr stderr

-- Repeatedly apply `f` to an input until the input stops changing. 'Show' constraint is required for better error reporting on the occasional infinite loop, and 'Ord' constraint is required for easy duplicate-checking via Sets. (If necessary, this could be removed with the Floyd tortoise-and-hare cycle detector <https://en.wikipedia.org/wiki/Cycle_detection#Floyd%27s_tortoise_and_hare>, although that is more complicated & probably a bit slower for our uses.)
-- A deterministic lookup in a finite table of n whole keys needs at most n
-- substitutions before it stabilizes or repeats a key. Infix rewrites have no
-- such bound: aa → a may take many passes even with only one rule.
fixedPoint :: (Show a, Eq a, Ord a) => (a -> a) -> a -> a
fixedPoint = fixedPoint' 5000 S.empty
 where
  fixedPoint' :: (Show a, Eq a, Ord a) => Int -> S.Set a -> (a -> a) -> a -> a
  fixedPoint' 0 _ _ i = error $ "Hit recursion limit: still changing after 5,000 iterations! Infinite loop? Last result: " ++ show i
  fixedPoint' n seen f i
    | i `S.member` seen = error $ "Cycle detected! Last result: " ++ show i ++ " with iterations left = " ++ show n ++ "; full history: " ++ show seen
    | otherwise =
        let i' = f i
        in if i' == i
           then i
           else fixedPoint' (n-1) (S.insert i seen) f i'

-- Regex search-and-replace. The pattern is compiled & the replacement parsed once per partial application (`f = sed before after`).
--
-- A broken rule is fatal: an invalid pattern, a rule which rewrites a pattern to itself, or a failure while rewriting
-- (eg. a replacement which refers to a group the pattern lacks) aborts with the rule & the input, the first time the rule
-- is used. (The regex libraries' own exceptions do not say *which* regexp went wrong, so we catch them to add that.)
-- It used to carry on, with the error message as the 'rewritten' text, which then turned up inside whatever title or
-- abstract was being cleaned: rules are added rarely, and a silently-skipped or garbage-emitting rule can do far more
-- damage than a build which stops.
sed :: T.Text -> T.Text -> T.Text -> T.Text
sed before after =
  let rule     = "'" <> before <> "' → '" <> after <> "'"
      broken :: T.Text -> String
      broken why = T.unpack ("Utils.sed: broken regex rewrite rule " <> rule <> why) -- OK: an exception's message is a `String`
      failed :: T.Text -> SomeException -> IO a
      failed context e = throwIO $ ErrorCall $ broken (context <> ": " <> tshow e)
      regex    = unsafePerformIO $ catch (compileRegexCached before) (failed " (invalid pattern)")
      template = compileTemplate (T.unpack after) -- OK: the template compiler walks a `String`
  in if before == after then error (broken ": it rewrites the pattern to itself (before == after)")
     -- (the input is forced first: if producing *it* fails, eg. in the rule applied before this one, that is not this rule's failure)
     else regex `seq` \s -> s `seq` unsafePerformIO $
             catch (evaluate (subRegexTemplate regex template s)) -- strict `Text`: forces the whole result here & now, so any exception is caught with the debugging info
                   (failed (" while rewriting '" <> s <> "'"))

-- Compiling a regex (parsing the pattern & building the TDFA automaton) costs far more than running it on a short string,
-- and `sed`/`sedMany` are called with the same handful of patterns for every author/title/tag/URL in the databases.
-- So we memoize compiled regexes by pattern string: recompiling was ~1/3 of `checkMetadata`'s runtime.
-- The table is capped in case some caller generates patterns dynamically (it then simply stops caching new ones).
regexCache :: IORef (Map.Map T.Text Regex)
regexCache = unsafePerformIO (newIORef Map.empty)
{-# NOINLINE regexCache #-}

compileRegexCached :: T.Text -> IO Regex -- (keyed by the pattern as `Text`: it is unpacked for regex-tdfa only on a miss)
compileRegexCached pat = do
  cache <- readIORef regexCache
  case Map.lookup pat cache of
    Just regex -> return regex
    -- An invalid pattern throws here (`sed` adds which rule it was). It must throw *before* the cache is touched:
    -- stored unevaluated, the failure was written into the cache itself, and every later lookup of any pattern rethrew it.
    Nothing    -> do regex <- evaluate (mkRegex (T.unpack pat)) -- OK: regex-tdfa compiles a `String`
                     atomicModifyIORef' regexCache (\c -> (if Map.size c >= 4096 then c else Map.insert pat regex c, ()))
                     return regex

-- list of regexp string rewrites
-- NOTE: the rule list is validated, & each rule compiled, once per partial application (`f = sedMany rules`), not once per string rewritten.
-- As with `replaceMany`, the *last* rule is applied first.
--
-- Most rules do not match most strings, so the rules are taken in groups, and a group is skipped outright when 1 combined
-- regex (the alternation of its patterns) finds no match: if no pattern of a group matches a string, then its first rule
-- leaves the string as it is, so the next rule sees the same string & does likewise, etc. That is 1 scan of the string per
-- group instead of 1 per rule (the 17 author-cleanup patterns were ~20% of `checkMetadata`).
sedMany :: [(T.Text,T.Text)] -> (T.Text -> T.Text)
sedMany regexps = let groups = map (\g -> (sedGroupMatches g, map (uncurry sed) g)) (groupsOf 24 (isUniqueList regexps))
                      -- every rule is compiled the first time the list is used, so that a broken rule aborts then & there
                      -- (see `sed`), rather than whenever, if ever, some string gets as far as its group:
                      valid  = foldr seq () (concatMap snd groups)
                  in \s -> valid `seq` foldr (\(mayMatch, fs) s' -> if mayMatch s' then foldr ($) s' fs else s') s groups
  where groupsOf :: Int -> [a] -> [[a]]
        groupsOf _ [] = []
        groupsOf n xs = let (a,b) = splitAt n xs in a : groupsOf n b

-- `sedMany` without the skipping of groups of rules: every rule is run on every string. The reference for tests.
sedManyUngrouped :: [(T.Text,T.Text)] -> (T.Text -> T.Text)
sedManyUngrouped regexps = let fs = map (uncurry sed) (isUniqueList regexps) in \s -> foldr ($) s fs

-- Could any of these rules change this string? A sound over-approximation: `True` whenever in doubt
-- (eg. if the combined pattern does not compile, as when 1 of the rules is itself broken: `sed` then reports that rule).
sedGroupMatches :: [(T.Text,T.Text)] -> (T.Text -> Bool)
sedGroupMatches rules
  | length rules < 2 = const True
  | otherwise        = maybe (const True) matchTestT compiled
  where patterns = map (T.unpack . fst) rules -- OK: regex-tdfa compiles a `String`
        combined = intercalate "|" (map (\p -> "(" ++ p ++ ")") patterns)
        -- compiled once: the same value is probed here (a match forces the whole compilation) & then used as the predicate
        compiled = unsafePerformIO $ do let regex = mkRegex combined
                                        r <- try (evaluate (matchTestT regex "")) :: IO (Either SomeException Bool)
                                        return (either (const Nothing) (const (Just regex)) r)

-- Test whether a list of rewrite rules gives the same result in any order, on a list of test inputs.
-- A rule list which is a `setLike` is applied in a different random order on every run, so a pair of rules which do not commute
-- on some input (eg. a general `^cs/` → `CS/` & a specific `^cs/c$` → `C (language)`) makes the output vary from build to build.
-- For every input which rule A changes, we check every other rule B: A-then-B must equal B-then-A.
-- Returns the violations as `(input, rule A, rule B, A-then-B, B-then-A)`; an empty list is a pass.
rewriteOrderDependence :: Eq s => (rule -> s -> s) -> [rule] -> [s] -> [(s, rule, rule, s, s)]
rewriteOrderDependence apply rules inputs =
  [ (i, a, b, ab, ba) | (n, a) <- rules', (i, ia) <- [ (i', ia') | i' <- inputs, let ia' = apply a i', ia' /= i' ]
                      , (m, b) <- rules', n /= m
                      , let ab = apply b ia, let ba = apply a (apply b i), ab /= ba ]
  where rules' = zip [(0::Int)..] rules

-- (`replace`/`split`/`hasKeyAL` copied from <https://hackage.haskell.org/package/MissingH-1.5.0.1/docs/src/Data.List.Utils.html> to avoid MissingH's dependency on regex-compat)
-- 'replace' requires that the 2 replacements be different, but otherwise does not impose any requirements like non-nullness or that any replacement happened. So it can be used to delete strings without replacement (`replace "foo" ""`), or 'just in case'. This is the list-generic version, for `FilePath`s & real lists; for `Text`, use `T.replace` (& `delete "foo"` as the shortcut for deletion).
-- For search-and-replace where you *know* you meant to change the input, use `replaceChecked`.
replace :: (Eq a, Show a) => [a] -> [a] -> [a] -> [a]
replace before after = if before == after then error ("Fatal error in `replace`: identical args (before == after): " ++ show before) else intercalate after . split before
-- NOTE: a `splitT` is unnecessary: `Data.Text.splitOn` is the `Text` equivalent (same results, including on an empty input).
-- NOTE: an empty input yields `[[]]` (1 empty field), exactly like `Data.Text.splitOn`, and *not* `[]` as the MissingH original did:
-- so a caller for whom 'no input' must mean 'no fields' has to check for the empty input itself.
split :: Eq a => [a] -> [a] -> [[a]]
split _ [] = [[]]
split delim str =
    let (firstline, remainder) = breakList (isPrefixOf delim) str
        in
        firstline : case remainder of
                                   [] -> []
                                   x -> if x == delim
                                        then [[]]
                                        else split delim
                                                 (drop (length delim) x)
  where
    breakList :: ([a] -> Bool) -> [a] -> ([a], [a])
    breakList func = spanList (not . func)
    spanList :: ([a] -> Bool) -> [a] -> ([a], [a])
    spanList _ [] = ([],[])
    spanList func list@(x:xs) =
        if func list
           then (x:ys,zs)
           else ([],list)
        where (ys,zs) = spanList func xs
hasKeyAL :: Eq a => a -> [(a, b)] -> Bool
hasKeyAL key list = key `elem` map fst list

-- list of fixed string rewrites
-- `T.replace` is a real substring search, where the generic list `replace` re-tests `isPrefixOf` at every character & rebuilds the
-- string, once per rule; with the 85 author rules × ~88k annotations, that was ~60% of the time spent reading the metadata databases.
-- The *last* rule is applied first. An empty search string is an error.
-- NOTE: the rules are validated once per partial application (`f = replaceMany rules`), not once per string rewritten:
-- they must be unique, and none may rewrite a string to itself (as the generic `replace` also requires).
replaceMany :: [(T.Text,T.Text)] -> (T.Text -> T.Text)
replaceMany rewrites = let rules = map check (isUniqueList rewrites) in \s -> foldr (uncurry T.replace) s rules
  where check rule@(before,after) = if before == after then error ("Fatal error in `replaceMany`: identical args (before == after): " ++ show before) else rule

-- specialize the `replace` family to deletion, as is the most common usecase:
-- Delete a substring from a Text
delete :: T.Text -> T.Text -> T.Text
delete "" = error "Utils.delete: passed an empty string to delete? That makes no sense and should never happen."
delete x  = T.replace x ""

-- Enable prefix & suffix string deletion for the common usecase of space-separated deletion.
--
-- If a string starts with a space, it is removed from the back (as a trailing suffix like "Title - Site name"); if it ends with a space, it is removed from the front (ie. "Site name - Title"); if it does neither, it is just deleted everywhere.
deleteMixed :: T.Text -> T.Text -> T.Text
deleteMixed "" _ = error "Utils.deleteMixed: passed an empty string to delete? That makes no sense and should never happen."
deleteMixed target str
    | T.head target == ' ' = fromMaybe str (T.stripSuffix (T.tail target) str)
    | T.last target == ' ' = fromMaybe str (T.stripPrefix (T.init target) str)
    | otherwise = delete target str

-- Put an unordered (`setLike`) list of search strings into a canonical order for a `*Many` function, such that the *longest* is
-- applied first (they apply the last element first): the only sensible order when one string can contain another, eg. deleting
-- " - Site" & " - Review - Site". The result no longer depends on the order of the list at all.
rulesLongestFirst :: [T.Text] -> [T.Text]
rulesLongestFirst = sortOn (\s -> (T.length s, s))

-- | Apply multiple mixed deletions in sequence
deleteMixedMany :: [T.Text] -> (T.Text -> T.Text)
deleteMixedMany xs = let xs' = isUniqueList xs in \s -> foldr deleteMixed s xs'

-- Delete multiple substrings from a Text
deleteMany :: [T.Text] -> (T.Text -> T.Text)
deleteMany xs = let xs' = isUniqueList xs in \s -> foldr delete s xs'

kvLookup :: T.Text -> [(T.Text, T.Text)] -> T.Text
kvLookup key xs = fromMaybe "" (lookup key xs)

kvDOI :: [(T.Text,T.Text)] -> T.Text
kvDOI = kvLookup "doi"

-- more rigid `replace`, intended for uses where a replacement is not optional but *must* happen.
-- `replaceChecked` will error out if any of these are violated: all arguments & outputs are non-null, unique, and the replacement happened.
replaceChecked :: (Eq a, Show a) => [a] -> [a] -> [a] -> [a]
replaceChecked before after str
  | any null variables                               = error $ "replaceChecked: some argument or output was null/empty: " ++ variablesS
  | before == after || after == str || str == before = error $ "replaceChecked: arguments were not unique: " ++ variablesS
  | not (after `isInfixOf` result)                   = error $ "replaceChecked: replacement did not happen! " ++ variablesS
  | otherwise                                        = result
  where result = replace before after str
        variables = [before, after, str, result]
        variablesS = show variables
replaceCheckedT :: T.Text -> T.Text -> T.Text -> T.Text
replaceCheckedT before after str
  | any T.null variables                             = error $ "replaceCheckedT: some argument or output was null/empty: " ++ variablesS
  | before == after || after == str || str == before = error $ "replaceCheckedT: arguments were not unique: " ++ variablesS
  | not (after `T.isInfixOf` result)                 = error $ "replaceCheckedT: replacement did not happen! " ++ variablesS
  | otherwise                                        = result
  where result = T.replace before after str
        variables = [before, after, str, result]
        variablesS = show variables
-- TODO: would it be useful to have a 'replaceDeleteStrict' which allows a "" `after` argument, since that's one of the most common use-cases?

-- a count, in ascending order:
frequency :: Ord a => [a] -> [(Int,a)]
frequency list = sort $ map (\l -> (length l, head l)) (group (sort list))

pairs :: [b] -> [(b, b)]
pairs l = [(x,y) | (x:ys) <- tails l, y <- ys]

-- Network.URI-based function to extract the 'host' domain of a URL. Return empty string if not sensible.
-- This additionally warns when an absolute HTTP(S) root URL lacks the trailing slash required by the Gwern.net style guide (ie. "https://example.com" must be written "https://example.com/"; this does not require a trailing slash on non-root paths, where it can change the URL's meaning). The warning still returns the hostname; it is not a failing test. Test.testConfigs checks this convention separately for author links.
-- URIs may have a whitelist of known schemes (mailto:, irc:) or may be an anchor fragment ('#foo') but then those are skipped. (Others are assumed to be malformed and fatally error.)
-- WARNING: due to the difficulty of getting Network.URI to accept unescaped Unicode, we attempt to escape it before processing, so `host` is operating on a somewhat different URL than you assume if it contains raw Unicode.
-- (With HTML5, it is valid to have unescaped Unicode in URLs, and Pandoc generates these rather than percent-encode them. However, with older standards, which Network.URI was written against, they are required to be percent-encoded.)
-- NOTE: `host` remembers its last answer. `Config.LinkIcon` asks for the host of the same URL once per rule (~300× per
-- link), and parsing the URL each time was half of all page-compilation time. Only a successful result is remembered, so
-- an `error` is thrown on every call as before; a warning about a URL is printed once rather than once per call.
-- (1 entry, not a table: the repeated calls are consecutive. Threads overwriting each other's entry cost only a re-parse.)
host :: T.Text -> T.Text
host p = unsafePerformIO $ do
  cached <- readIORef hostLast
  case cached of
    Just (p', h) | p' == p -> return h
    _ -> do let h = hostParse p
            h `seq` writeIORef hostLast (Just (p, h))
            return h

hostLast :: IORef (Maybe (T.Text, T.Text))
hostLast = unsafePerformIO (newIORef Nothing)
{-# NOINLINE hostLast #-}

hostParse :: T.Text -> T.Text
hostParse p = if T.head p `elem` ['#', '!'] || isInflationURL p then "" else
  case parseURIReference (escapedURIString p) of
    Nothing -> DT.trace ("Utils.host: Invalid URL; input was: " ++ show p) ""
    Just uri' ->
        let scheme = uriScheme uri'
        in if null scheme || scheme == "mailto:" || scheme == "irc:" then "" -- skip anchor fragments, emails, IRC
           else if not (scheme == "http:" || scheme == "https:")  -- Only process HTTP/HTTPS URLs
           then error $ "Utils.host: Unsupported scheme; input was: " ++ show p ++ "; parsed URI was: " ++ show uri' ++ "; scheme was: " ++ show scheme
           else if isRelativeReference (uriToString id uri' "")  -- Check if it's a relative URL
           then error $ "Utils.host: Relative URL; input was: " ++ show p ++ "; parsed URI was: " ++ show uri'
           else case uriAuthority uri' of
                Nothing -> error $ "Utils.host: No authority in URL; input was: " ++ show p ++ "; parsed URI was: " ++ show uri'
                Just auth ->
                       if null (uriPath uri')  -- If the path is empty, it means the trailing slash is missing
                       then unsafePerformIO (printRed ("Utils.host: Root domain lacks trailing slash; original input was: " <> tshow p <> "; parsed URI was: " <> tshow uri') >>
                                              return (T.pack $ uriRegName auth)) -- OK: a `Network.URI` component
                       else T.pack $ uriRegName auth -- OK: a `Network.URI` component

-- The output of a subprocess (or any other UTF-8 bytes) as `Text`, decoded once; malformed input is replaced, not fatal.
-- (This used to be spelled `T.pack . U.toString`: decoded into a `String`, then packed.)
outputText :: BL.ByteString -> T.Text
outputText = TE.decodeUtf8With lenientDecode . BL.toStrict

escapeUnicode :: T.Text -> T.Text
escapeUnicode = T.pack . escapedURIString -- OK: `Network.URI` escapes a `String`

-- The escaped URL as `Network.URI` wants it, a `String`: its parsers are the only consumers here, so the escaped form is
-- never packed just to be unpacked again.
escapedURIString :: T.Text -> String
escapedURIString = escapeURIString isUnescapedInURI . T.unpack -- OK: `Network.URI` escapes a `String`

-- Note: an 'any' operator should not depend on the order of the set-like list input, since we operate on finite lists and do not need to short-circuit on infinite lists
-- However, these helpers do not need `setLike` because `any` is already order-independent:
-- no caller can observe the list order through the Bool result.
-- Config lists passed in should already be wrapped in `setLike` at their definition site.
-- (The `String` versions are for `FilePath`s; text uses the `T` ones.)
anyInfix, anyPrefix, anySuffix :: String -> [String] -> Bool
anyInfix  p = any (`isInfixOf`  p)
anyPrefix p = any (`isPrefixOf` p)
anySuffix p = any (`isSuffixOf` p)

-- | `flip anyInfixT` for a long fixed list of needles (hundreds): equivalent, but 1 pass over the haystack instead of 1
-- search per needle. The needles are compiled into a trie once per partial application, so bind the result at the top
-- level: `matcher = anyInfixOfList bigList`. (At each position of the haystack, the trie is descended for as long as
-- some needle continues to match there. An earlier version indexed the needles by their first 2 characters, which left
-- the 300+ `https://…` needles of the archive whitelist to be tried one by one at the start of every URL.)
anyInfixOfList :: [T.Text] -> T.Text -> Bool
anyInfixOfList needles = scan
  where trie = foldl' (flip insertNeedle) (InfixTrie False M.empty) needles
        scan haystack = matchHere trie haystack || case T.uncons haystack of
                                                      Nothing        -> False
                                                      Just (_, rest) -> scan rest
        -- does some needle start exactly here?
        matchHere (InfixTrie True _)         _ = True
        matchHere (InfixTrie False children) t = case T.uncons t of
                                                   Nothing      -> False
                                                   Just (c, t') -> maybe False (`matchHere` t') (M.lookup c children)

-- A needle ends at this node; the continuations by next character.
data InfixTrie = InfixTrie !Bool !(M.Map Char InfixTrie)

insertNeedle :: T.Text -> InfixTrie -> InfixTrie
insertNeedle needle (InfixTrie end children) = case T.uncons needle of
  Nothing        -> InfixTrie True children
  Just (c, rest) -> InfixTrie end (M.insert c (insertNeedle rest (fromMaybe (InfixTrie False M.empty) (M.lookup c children))) children)

anyInfixT, anyPrefixT, anySuffixT :: T.Text -> [T.Text] -> Bool
anyInfixT  p = any (`T.isInfixOf`  p)
anyPrefixT p = any (`T.isPrefixOf` p)
anySuffixT p = any (`T.isSuffixOf` p)

-- | Returns true if the given list contains any of the elements in the search list.
hasAny :: Eq a => [a]           -- ^ List of elements to look for
       -> [a]                   -- ^ List to search
       -> Bool                  -- ^ Result
hasAny search = any (`elem` setLike search)

-- `Data.List.intersect` for large lists: same result (elements of the first list, in order, which are in the second),
-- but 𝒪(n log n) rather than 𝒪(n × m). `Data.List`'s `intersect`/`union`/`\\` & `elem`-in-a-loop are banned by a lint in the site sync,
-- because they go quadratic silently as the databases grow (cf. `GTX.rewriteLinkMetadata`).
intersectOrd :: Ord a => [a] -> [a] -> [a]
intersectOrd xs ys = let ys' = S.fromList ys in filter (`S.member` ys') xs

-- `Data.List.(\\)` for large lists: the elements of the first list, in order, which are not in the second.
-- NOTE: this is set difference (*every* occurrence of a shared element is dropped), where `\\` drops 1 occurrence per occurrence
-- in the second list; the two agree whenever the first list has no duplicates or the second is a sub-list of it.
differenceOrd :: Ord a => [a] -> [a] -> [a]
differenceOrd xs ys = let ys' = S.fromList ys in filter (`S.notMember` ys') xs

-- Data.Text equivalent of `System.FilePath.takeExtension`
takeExtension :: T.Text -> T.Text
takeExtension f = T.reverse $
                  T.takeWhile ('.' /=) $
                  (if '#' `T.elem` f then T.dropWhile (/='#') else id) $
                  T.reverse f

-- | 'repeated' finds only the elements that are present more than once in the list.
-- Example:
--
-- > repeated  "foo bar" == "o"
repeated :: Ord a => [a] -> [a]
repeated xs = M.keys $ M.filter (> (1::Int)) $ M.fromListWith (+) [(x,1) | x <- xs]

-- eg. 'calculateDateSpan "1939-09-01" "1945-05-08"' → 2077
-- or 'calculateDateSpan "1939-09" "1945-05"' → 2070 (where the day is assumed to be the first of the month)
-- or mixed, 'calculateDateSpan "1939-09" "1945-05-02"' → 2071
calculateDateSpan :: T.Text -> T.Text -> Int
calculateDateSpan start end =
    let startDate = parseDate start
        endDate = parseDate end
    in calculateDays startDate endDate

parseDate :: T.Text -> Day
parseDate date
  | T.length date < 4 || T.length date > 10 = error $ "Utils.parseDate: passed invalid date which is not YYYY-MM(-DD)? Was " ++ dateStr
  | otherwise =
    case parseTimeM True defaultTimeLocale "%Y-%m-%d" dateStr of -- 'YYYY-MM-DD'
        Just day -> day
        Nothing -> case parseTimeM True defaultTimeLocale "%Y-%m" (take 7 dateStr) of -- retry as 'YYYY-MM-?'
            Just day -> day
            Nothing -> case parseTimeM True defaultTimeLocale "%Y" (take 4 dateStr) of -- retry as 'YYYY?'
                         Just day -> day
                         Nothing  -> error $ "Utils.parseDate: Invalid date format (could not be parsed as YYYY-MM-DD, YYYY-MM, or YYYY): " ++ dateStr
  where dateStr = T.unpack date -- OK: `Data.Time`'s parser takes a `String`

calculateDays :: Day -> Day -> Int
calculateDays start end = fromInteger $ succ $ diffDays end start  -- succ to make it inclusive

-- return the Unix timestamp ('%D') of the most recently modified file in a given directory:
getMostRecentlyModifiedDir :: FilePath -> IO String
getMostRecentlyModifiedDir dir = do
  files <- listDirectory dir
  modTimes <- forM files $ \file -> do
    let path = dir </> file
    isFile <- doesFileExist path
    if isFile
       then Just . round . utcTimeToPOSIXSeconds <$> getModificationTime path
       else return Nothing
  let timestamps = [ t | Just t <- modTimes ]
      mostRecent = if null timestamps then (0::Integer) else maximum timestamps
  return (show mostRecent)

-- > formatIntWithCommas 1234567 → "1,234,567"; (-100) → "-100" (the sign is not a digit to group: this gave "-,100")
formatIntWithCommas :: Int -> T.Text
formatIntWithCommas n = let (sign, digits) = T.span (=='-') (tshow n)
                        in sign <> T.reverse (T.intercalate "," (T.chunksOf 3 (T.reverse digits)))

-- Format an Int number of days by days/months/years.
-- unit-tests: `[(d,e,formatDaysInLargestUnit d) | (d,e) <- [(0, "0d"),(1, "1d"),(29, "29d"),(30, "30d"),(31, "1m"),(45, "1m"),(46, "1m"),(47, "2m"),(59, "2m"),(60, "2m"),(61, "2m"),(89, "3m"),(90, "3m"),(91, "3m"),(180, "6m"),(364, "12m"),(365, "1y"),(366, "1y"),(400, "1y"),(730, "2y"),(1095, "3y"),(3652, "10y")], formatDaysInLargestUnit d /= e]`
formatDaysInLargestUnit :: Int -> T.Text
formatDaysInLargestUnit days
    | days < 0   = error $ "Utils.formatDaysInLargestUnit: passed a negative number of days, which is nonsensical? Was: " ++ show days
    | days < 31  = tshow days <> "d"
    | days < 365 = let
                     monthsFloat = (fromIntegral days * 12 :: Double) / 365.25
                     months      = max 1 (floor (monthsFloat + 0.48)) :: Int
                   in  tshow months <> "m"
    | otherwise  = let years = days `div` 365
                   in  tshow years <> "y"

-- defined here and used elsewhere in Utils, but re-exported from Inflation to avoid circular dependencies
isInflationURL :: T.Text -> Bool
isInflationURL "" = False
isInflationURL u  = T.head u == '$' || T.head u == '₿'

isInflationLink :: Inline -> Bool
isInflationLink (Link _ _ (y, _))         = isInflationURL y
isInflationLink (Span (_, _, [(k, _)]) _) = k == "inflation"
isInflationLink _                         = False

-- | Truncates a string to a maximum length, breaking at the last space
--   before or at the limit and appending "…". Returns the original string
--   if it's within the limit. Handles edge cases for short max lengths.
--
--   This is useful for, eg. truncating titles to fit in a certain column length, like on /index, where titles can't be >30 without risking line-wrapping.
truncateString :: Int -> T.Text -> T.Text
truncateString maxLen string
    | T.null string = error $ "Utils.truncateString called on an empty string; this makes no sense. Truncation length: " ++ show maxLen
    | maxLen < 1 = error $ "Utils.truncateString called with a nonsensical max string length: " ++ show maxLen ++ "; on the string: " ++ show string
    | T.length string <= maxLen = string            -- Already fits
    | maxLen < 3                = T.take maxLen string -- Too short for ellipsis
    | otherwise =
        let -- Leave space for "…": the potential prefix where the break might occur
            prefix       = T.take (maxLen - 3) string
            -- the prefix up to & including its *last* space, if any
            prefixSpaced = T.dropWhileEnd (/= ' ') prefix
        in if T.null prefixSpaced
           then prefix <> "…"                                        -- No suitable space found: hard truncate the prefix
           else T.take (T.length prefixSpaced - 1) string <> "…"     -- truncate just before that last space

-- use Data.Vector to permute a list:
shuffleList :: [a] -> IO [a]
shuffleList []  = return []
shuffleList [x] = return [x]
shuffleList xs = do
  let v = V.fromList xs
  mv <- V.thaw v
  let n = MV.length mv
  mapM_ (\i -> do j <- randomRIO (i, n - 1)
                  MV.swap mv i j) [0..n-2]
  V.toList <$> V.freeze mv

-- Help enforce set-like invariants on config lists (see Hyrum's law <https://www.hyrumslaw.com/>).
-- By shuffling config lists every run, we break any downstream caller's illicit dependency on ordering of 'set-like lists'.
-- (We cannot use actual `Data.Set.Sets` here because there are too many list-only functions,
-- and casting back to a list will create a list whose ordering can be accidentally depended on anyway.)
setLike :: [a] -> [a]
setLike []  = []
setLike [x] = [x]
setLike xs = unsafePerformIO (shuffleList xs)
{-# NOINLINE setLike #-}
