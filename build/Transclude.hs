{-# LANGUAGE OverloadedStrings #-}
{- | Static (compile-time) transclusion: replace include-links with the content they refer to.

EXPERIMENTAL PROTOTYPE (2026-12-29): used only by the `transclude` command, not by the site build.

`transclude.js` (with `content.js` & `annotations.js`) does transclusion in the reader's browser, & is the authority on how it works:
see its header comment for what every option means. This is a reimplementation on the Pandoc AST, so it must be updated when the JS
changes; whatever it does not know, it leaves as an include-link for the JS to handle, with a reason in the messages.

HOW MUCH TO EXPAND is up to the caller (`Options`), as a full expansion can be colossal: annotations transclude their backlinks, which
transclude their contexts, & so on. By default (`StrictOnly`), only what the browser would transclude at page load is expanded; all lazy
includes stay lazy. `Depth n` expands every include, lazy or not, but only n levels deep. Any of these can be bounded by size as well.
Expansion is breadth-first: a pass over the page expands 1 level, so a size limit is spent on the page's own includes before nested ones.
An include which would exceed the limit is left for the JS, and later, smaller ones may still fit.

CYCLES are always detected & cut: each include-link in included content is marked with the chain of includes which led to it. The caller
can choose to fail instead, and gets each cycle as a list of URLs.

SOURCES: local pages (whole, `#id`, or a `#a:b` range), annotations, `/metadata/` fragments (backlinks etc), code & text files, documents
& live or archived external pages (as <iframe>s), images, video, & audio (captioned with their annotation).
NOT DONE, as they need a live API or a transform which exists only in the JS: Wikipedia, GitHub issues, tweets; `.include-rectify-not` &
`.include-localize-not`; highlighting the target of a block context.

DIFFERENCES from the JS: the AST has no <section>, & a section ends only at the next header, so an included section which is followed by
more text of its host is wrapped in a div; block quotes & paragraphs cannot have classes, so those of annotations are on a div or span
inside; and footnotes & the table of contents need no work, as Pandoc makes them on output. -}
module Transclude (defaultOptions, transclude, Extent(Depth, Everything, StrictOnly), Options(extent, failOnCycle, maxBytes, Options),
                   Site(annotationOf, fragmentOf, frameOf, pageOf, Site, textOf)) where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (evalState, get, gets, modify', put, runState, runStateT, State, StateT) -- transformers
import qualified Data.ByteString as B (length)
import Data.Char (isAlphaNum, isDigit)
import Data.Either (isRight, rights)
import Data.Functor.Const (Const(Const, getConst))
import Data.Functor.Identity (Identity(Identity, runIdentity))
import Data.List (find, partition)
import qualified Data.Map.Strict as M (keysSet, member)
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Monoid (First(First, getFirst))
import qualified Data.Set as S (insert, member, Set)
import qualified Data.Text as T (all, concat, drop, intercalate, isInfixOf, isPrefixOf, isSuffixOf, length, lines, null, replace, span, splitOn, strip,
                                 stripPrefix, take, toLower, uncons, unwords, words, Text)
import Data.Text.Encoding (encodeUtf8)

import Text.Pandoc (def, runPure, writeMarkdown, WrapOption(WrapNone), WriterOptions(writerExtensions, writerWrapText))
import Text.Pandoc.Definition (nullAttr, Attr, Block(BlockQuote, BulletList, CodeBlock, DefinitionList, Div, Figure, Header, LineBlock, OrderedList, Para,
                               Plain, RawBlock, Table), Caption(Caption), Cell(Cell), Format(Format), Inline(Cite, Code, Emph, Image, Link, Note, Quoted,
                               SmallCaps, SoftBreak, Space, Span, Str, Strikeout, Strong, Subscript, Superscript, Underline), Pandoc(Pandoc), Row(Row),
                               TableBody(TableBody), TableFoot(TableFoot), TableHead(TableHead))
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (query, walk, walkM)

import EssaySource (anchorIndex)
import Metadata.LinkKey (keyText, toKey)
import URLParts (dropSuffix, hasFragment, splitFragment, splitURL, URLParts(URLParts))
import Utils (anySuffixT, markdownExtensions, tshow)

-- * Interface

data Extent = StrictOnly  -- ^ what the browser would transclude at page load: `.include-strict`, at any depth
            | Depth Int   -- ^ every include, but only this many levels deep
            | Everything
  deriving (Eq, Show)

data Options = Options { extent      :: Extent
                       , maxBytes    :: Maybe Int -- ^ of the expanded page, as Markdown (approximately: nesting in lists can add indentation)
                       , failOnCycle :: Bool }

defaultOptions :: Options
defaultOptions = Options StrictOnly Nothing False

-- | How to load things, by URL (without the domain, if local). `Nothing` if there is no such thing.
-- Links should already have their final IDs & `.link-annotated` classes (`LinkMetadata.hasAnnotationPage`): the JS decides by that class
-- whether to transclude an annotation; & automatic IDs like `#smith-2020` can be neither targeted nor deduplicated if they are missing.
data Site m = Site { pageOf       :: T.Text -> m (Maybe Pandoc)
                   , annotationOf :: T.Text -> m (Maybe [Block]) -- ^ the parsed `/metadata/annotation/` fragment of a URL
                   , fragmentOf   :: T.Text -> m (Maybe [Block]) -- ^ any other `/metadata/` fragment, by its own path
                   , textOf       :: T.Text -> m (Maybe T.Text)
                   , frameOf      :: T.Text -> m (Maybe T.Text) } -- ^ what to show in a frame for an external URL: its archive, or itself if live

-- | Expand the include-links of the page at this path. Returns the page, and messages: what was expanded, what was left for the JS & why,
-- and any IDs which had to be dropped. If `failOnCycle` and there are any, it instead returns the cycles: each a chain of URLs, from an
-- include to its repetition. (Only among the includes which the options allow to be expanded.)
transclude :: Monad m => Options -> Site m -> T.Text -> Pandoc -> m (Either [[T.Text]] (Pandoc, [T.Text]))
transclude options site host doc@(Pandoc meta blocks) = do
    let start = mark [host] "" blocks
    (blocks', progress) <- runStateT (passes 1 start) $ Progress (M.keysSet $ anchorIndex doc) [] [] (bytesOf blocks) False
    return $ if failOnCycle options && not (null $ cycles progress) then Left (reverse $ cycles progress)
             else Right (Pandoc meta (closeSections blocks'), reverse $ messages progress)
  where
    passes n current
      | Depth limit <- extent options, n > limit = walkM (stop $ "deeper than " <> tshow limit) current
      | otherwise = do
          modify' $ \p -> p { changed = False }
          next <- expand options site 0 Open $ walk (renameKey nextKey nowKey) current
          again <- gets changed
          if again then passes (n + 1 :: Int) next else return next
    stop reason x@(Link (i,c,ks) t target) | isJust (lookup nextKey ks) = do unless (extent options == StrictOnly) $ leave (absolute (chainOf nextKey ks) $ fst target) reason
                                                                             return $ Link (i, c, filter ((/= nextKey) . fst) ks) t target
                                           | otherwise = return x
    stop _ x = return x

-- * State

data Progress = Progress { used     :: S.Set T.Text -- ^ the IDs on the page so far
                         , messages :: [T.Text]     -- ^ most recent first
                         , cycles   :: [[T.Text]]
                         , bytes    :: Int
                         , changed  :: Bool }

type Expand m = StateT Progress m

report, claimID :: Monad m => T.Text -> Expand m ()
report message = modify' $ \p -> p { messages = message : messages p }
claimID ident  = modify' $ \p -> p { used = S.insert ident (used p) }

leave :: Monad m => T.Text -> T.Text -> Expand m ()
leave url reason = report $ "left " <> url <> ": " <> reason

-- Pending include-links are marked by an attribute holding their chain of includes, outermost first. Those inserted in one pass must wait
-- for the next one, hence 2 keys. (A URL cannot contain a newline.)
nowKey, nextKey :: T.Text
nowKey  = "transclude-now"
nextKey = "transclude-next"

renameKey :: T.Text -> T.Text -> Inline -> Inline
renameKey old new (Link (i,c,ks) t target) = Link (i, c, [(if k == old then new else k, v) | (k,v) <- ks]) t target
renameKey _ _ x = x

unmark :: Inline -> Inline
unmark (Link (i,c,ks) t target) = Link (i, c, [kv | kv@(k,_) <- ks, k `notElem` [nowKey, nextKey]]) t target
unmark x = x

chainOf :: T.Text -> [(T.Text,T.Text)] -> [T.Text]
chainOf key' = maybe [] (T.splitOn "\n") . lookup key'

-- | The host's own self-links stay as written, in case they are not expanded; in included content, `mark` has qualified them.
absolute :: [T.Text] -> T.Text -> T.Text
absolute chain url | "#" `T.isPrefixOf` url = T.concat (take 1 chain) <> url
                   | otherwise              = url

-- Also qualify a self-link, which would otherwise come to refer to whatever page it is included into.
mark :: [T.Text] -> T.Text -> [Block] -> [Block]
mark chain path = walk go
  where go (Link (i,c,ks) t (url,title)) | isIncludeLink c = Link (i, c, ks ++ [(nextKey, T.intercalate "\n" chain)]) t
                                                                  (if "#" `T.isPrefixOf` url then path <> url else url, title)
        go x = x

bytesOf :: [Block] -> Int
bytesOf = either (const 0) (B.length . encodeUtf8) . runPure . writeMarkdown def { writerExtensions = markdownExtensions, writerWrapText = WrapNone }
          . Pandoc mempty . walk unmark

-- * Where to insert

data Content = Inlines [Inline] | Blocks [Block]

-- | What can hold a section? A list item cannot (the JS splits the list to move the section out of it), nor what cannot even be split.
data Container = Open | Item | Closed deriving Eq

-- | Expand the pending links in some blocks, inside a section of this level.
expand :: Monad m => Options -> Site m -> Int -> Container -> [Block] -> Expand m [Block]
expand options site = go
  where
    go _ _ [] = return []
    go level container (Header l a text : rest) = do
      text' <- heading text
      (Header l a text' :) <$> go (if container == Open then l else level) container rest
    go level container (b : rest) = do
      b' <- block level container b
      (b' ++) <$> go level container rest

    block level container b = case b of
      Para  text         -> paragraph level container False text
      Plain text         -> paragraph level container True text
      Div attr blocks    -> (\x -> [Div attr x]) <$> go level Open blocks
      BlockQuote blocks  -> (\x -> [BlockQuote x]) <$> go level Open blocks
      BulletList items   -> splitList container BulletList <$> mapM (go level (inItem container)) items
      OrderedList a items -> splitList container (OrderedList a) <$> mapM (go level (inItem container)) items
      _                  -> (: []) <$> descend (const $ go level Closed) (inert "inside a line block or a term") b
    inItem container = if container == Closed then Closed else Item

    -- Links in a header etc: only inline content can replace them.
    heading = inline 0 Closed "inside a header"
    inert   = inline 0 Closed
    inline level container reason text = case splitLink text of
      Nothing -> notes text
      Just (_, link, _, fill) -> do
        content <- resolve options site level container (Just reason) link
        case content of Just (Inlines new) -> inline level container reason (fill new)
                        _                  -> inline level container reason (fill [unmark link])
    notes = walkM note
    note (Note blocks) = Note <$> go 0 Closed blocks
    note x             = return x

    paragraph level container plain text = case splitLink text of
      Nothing -> do text' <- notes text
                    return [wrap text' | not (null text')]
      Just (before, link, after, fill) -> do
        content <- resolve options site level container Nothing link
        case content of
          Nothing -> paragraph level container plain (fill [unmark link])
          Just (Inlines new) -> paragraph level container plain (dropPeriod $ fill new)
            where dropPeriod x | all blank (dropStop after) = if null after then x else take (length x - length after) x
                               | otherwise = x
          Just (Blocks new) -> do
            let keep part | plain, not (any isHeader new) = not (all blank $ dropStop part) -- there is no <p> to split, only the <li> itself
                          | otherwise = not (all blank part) && any (unduplicated new) (query linkURLs part)
            before' <- if keep before then notes before else return []
            after'  <- if keep after then paragraph level container plain (dropWhile blank after) else return []
            return $ [wrap before' | not (null before')] ++ asSection container new ++ after'
      where wrap = if plain then Plain else Para

    -- The JS removes text next to an included block if it has no links (except to what the block links to), as "surely extraneous".
    linkURLs (Link _ _ (url,_)) = [url]
    linkURLs (Note _)           = [""]
    linkURLs _                  = []
    unduplicated :: [Block] -> T.Text -> Bool
    unduplicated new url = not ("http" `T.isPrefixOf` url) || url `notElem` query linkURLs new

blank :: Inline -> Bool
blank x = x == Space || x == SoftBreak || x == Str ""

-- A period after an include-link is removed along with it.
dropStop :: [Inline] -> [Inline]
dropStop text = case dropWhile blank text of (Str "." : rest) | all blank rest -> []
                                             rest -> rest

isHeader :: Block -> Bool
isHeader b = not $ null [() | Header{} <- universe b]
  where universe x = x : query (\y -> [y :: Block]) x

-- Internal markers, which `closeSections` & `splitList` get rid of: an included section, & one which still has to move out of a list.
sectionClass, escapeClass :: T.Text
sectionClass = "transclude-section"
escapeClass  = "transclude-escape"

asSection :: Container -> [Block] -> [Block]
asSection container new | not (any isHeader new) = new
                        | container == Item      = [Div ("",[escapeClass],[]) new]
                        | otherwise              = [Div ("",[sectionClass],[]) new]

-- | Move included sections out of a list, by splitting it.
splitList :: Container -> ([[Block]] -> Block) -> [[Block]] -> [Block]
splitList container list = go
  where
    go items = case break (any escaping) items of
      (kept, []) -> [list kept | not (null kept)]
      (kept, item : rest) -> let (before, found) = break escaping item
                             in [list kept' | let kept' = kept ++ [before | not (null before)], not (null kept')] ++
                                map settle (take 1 found) ++ go ([after | let after = drop 1 found, not (null after)] ++ rest)
    escaping (Div (_,c,_) _) = escapeClass `elem` c
    escaping _               = False
    settle (Div _ blocks) | container /= Item = Div ("",[sectionClass],[]) blocks
    settle x = x

-- | An included section can simply be spliced in if the section would end there anyway; otherwise it needs a div to end it.
closeSections :: [Block] -> [Block]
closeSections [] = []
closeSections (Div (_,c,_) inner : rest) | sectionClass `elem` c = (if ends rest then (inner' ++) else (Div ("",["include-wrapper-block"],[]) inner' :)) rest'
  where inner' = closeSections inner
        rest'  = closeSections rest
        level  = fromMaybe 1 $ listToMaybe $ query headerLevels inner'
        ends (RawBlock _ html : more) | "<!--" `T.isPrefixOf` html = ends more
        ends (Div (_,c',_) (first@Header{} : _) : _) | sectionClass `elem` c' = ends [first]
        ends (Header l _ _ : _) = l <= level
        ends blocks = null blocks
closeSections (b : rest) = fromIdentityBlock b : closeSections rest
  where fromIdentityBlock x = runIdentity $ descend (const $ Identity . closeSections) Identity x

headerLevels :: Block -> [Int]
headerLevels (Header l _ _) = [l]
headerLevels _              = []

-- | Find the first pending link in some text: what is before & after it, splitting any formatting around it, and how to replace it.
splitLink :: [Inline] -> Maybe ([Inline], Inline, [Inline], [Inline] -> [Inline])
splitLink [] = Nothing
splitLink (x : rest)
  | Link (_,_,ks) _ _ <- x, isJust (lookup nowKey ks) = Just ([], x, rest, (++ rest))
  | Just (wrap, wrap', inner) <- formatting x, Just (before, link, after, fill) <- splitLink inner =
      Just ([wrap before | not (null before)], link, [wrap' after | not (null after)] ++ rest, \new -> wrap (fill new) : rest)
  | otherwise = (\(before, link, after, fill) -> (x : before, link, after, (x :) . fill)) <$> splitLink rest
  where
    formatting y = case y of
      Emph t        -> same Emph t
      Strong t      -> same Strong t
      Underline t   -> same Underline t
      Strikeout t   -> same Strikeout t
      Superscript t -> same Superscript t
      Subscript t   -> same Subscript t
      SmallCaps t   -> same SmallCaps t
      Quoted q t    -> same (Quoted q) t
      Span a@(_,c,_) t -> Just (Span a, Span ("",c,[]), t) -- the ID stays with the first part
      _             -> Nothing
    same wrap t = Just (wrap, wrap, t)

-- * What to insert

data Source = Page T.Text | Annotation T.Text | Fragment T.Text | CodeFile T.Text | Frame T.Text | Remote T.Text | Media T.Text
  deriving Eq

-- | An include-link, with all aliases resolved.
data Spec = Spec { source   :: Source
                 , key      :: T.Text         -- ^ identifies the content, to detect cycles
                 , anchors  :: [T.Text]       -- ^ none, an ID, or the 2 ends of a range (which may be empty)
                 , unwrap   :: Bool
                 , context  :: Maybe Bool     -- ^ the containing block, & is it "expanded"?
                 , omit     :: Selection
                 , only     :: Maybe Selection
                 , template :: T.Text
                 , suffix   :: T.Text }

data Selection = Selection { firstOnly :: Bool, selectors :: [Selector] }

isIncludeLink :: [T.Text] -> Bool
isIncludeLink = any (`elem` includeClasses)

includeClasses :: [T.Text]
includeClasses = ["include", "include-annotation", "include-content", "include-strict", "include-lazy", "include-even-when-collapsed", "include-unwrap",
                  "include-block-context", "include-rectify-not", "include-identify-not", "include-localize-not", "include-block-context-expanded",
                  "include-annotation-partial-inline", "include-annotation-partial", "include-annotation-core", "include-content-core",
                  "include-content-no-header", "include-caption-not"]

-- | Pandoc drops the `data-` of attributes in HTML, but not in Markdown.
dataKey :: T.Text -> [(T.Text,T.Text)] -> Maybe T.Text
dataKey k ks = lookup ("data-" <> k) ks <|> lookup k ks

-- | A link to this site may have been written with the domain.
localURL :: T.Text -> T.Text
localURL url = let canonical = keyText (toKey url) in if "/" `T.isPrefixOf` canonical then canonical else url

interpret :: Attr -> T.Text -> Either T.Text Spec
interpret (_,classes,ks) url0
  | (bad:_) <- [c | c <- classes, "include-" `T.isPrefixOf` c, c `notElem` includeClasses ++ ["include-spinner", "include-spinner-not"]] = Left $ "unknown option " <> bad
  | (bad:_) <- filter has ["include-rectify-not", "include-localize-not"] = Left $ "unsupported option " <> bad
  | annotation, not (full || "link-annotated-partial" `elem` classes) = Left "has no annotation"
  | otherwise = do
      from <- if annotation then Right (Annotation url) else contentSource classes ks url
      omitted  <- selection "include-selector-not" noHeader $
                    concat [[".annotation-abstract", ".file-includes", "figure", ".data-field-separator"] | partial] ++
                    concat [["header", "#page-metadata .link-tags", "#page-metadata .page-metadata-fields", "#footnotes", "#backlinks-section",
                             "#similars-section", "#link-bibliography-section"] | has "include-content-core"] ++
                    concat [["h1", "h2", "h3", "h4", "h5", "h6"] | noHeader] ++
                    [".caption-wrapper" | has "include-caption-not"]
      selected <- selection "include-selector" False $ concat [[".annotation-abstract", ".file-includes"] | has "include-annotation-core"]
      fill <- if annotation then templateName else Right ""
      return Spec { source = from, omit = omitted, only = if null (selectors selected) then Nothing else Just selected, template = fill
                  , anchors = targets, unwrap = has "include-unwrap" || noHeader, suffix = if partial then "-partial" else ""
                  , context = if has "include-block-context-expanded" then Just True else if has "include-block-context"
                                then Just (maybe False (elem "expanded" . map T.strip . T.splitOn "|") $ dataKey "block-context-options" ks) else Nothing
                  , key = (if annotation then url <> " (annotation)" else fst $ splitFragment url) <>
                          (if null targets then "" else "#" <> T.intercalate ":" targets) }
  where
    has = (`elem` classes)
    url = localURL url0
    full = has "link-annotated"
    partial = has "include-annotation-partial" || has "include-annotation-partial-inline"
    noHeader = has "include-content-no-header"
    wanted = has "include-annotation" || partial || has "include-annotation-core"
    -- With an annotation, it is the default; without (or only a partial one), it must be asked for.
    annotation = if full then not (has "include-content" || has "include-content-core") else wanted
    targets | Just ids <- dataKey "target-id" ks, not (T.null ids) = T.words ids
            | annotation || T.null hash = []
            | otherwise = T.splitOn ":" hash
    hash = T.drop 1 $ snd $ splitFragment url
    templateName = case fromMaybe "" (dataKey "include-template" ks) of
      "" -> Right $ if has "include-annotation-partial-inline" then "annotation-partial-inline" else "annotation-blockquote-inside"
      "$popFrameTemplate" -> Right "annotation-blockquote-not"
      name | name `elem` ["annotation-blockquote-inside", "annotation-blockquote-not", "annotation-blockquote-outside", "annotation-partial-inline"] -> Right name
           | otherwise -> Left $ "unknown template " <> name
    selection name first extra = do
      let listed = maybe [] (T.splitOn ",") (dataKey name ks) ++ extra
          options = T.splitOn "|" $ fromMaybe "" $ dataKey (name <> "-options") ks <|> dataKey "include-selector-general-options" ks
      parsed <- maybe (Left $ "unsupported selector in " <> T.intercalate "," listed) Right $ mapM parseSelector $ filter (not . T.null) $ map T.strip listed
      return $ Selection (first || "first" `elem` map T.strip options) parsed

-- | `Content.contentTypes`, in the same order of precedence.
contentSource :: [T.Text] -> [(T.Text,T.Text)] -> T.Text -> Either T.Text Source
contentSource classes ks url
  | dataKey "link-content-type" ks == Just "local-document" = Right $ Frame url
  | not local = if any (`T.isInfixOf` url) [".wikipedia.org/wiki/", "//twitter.com/", "//x.com/"] || "!W" `T.isPrefixOf` url ||
                   ("https://github.com/" `T.isPrefixOf` url && "/issues/" `T.isInfixOf` url)
                then Left "needs a live API or JS transform"
                else if "https://upload.wikimedia.org/" `T.isPrefixOf` url && ext images then Right $ Media url
                else Right $ Remote $ fromMaybe url $ dataKey "url-archive" ks <|> dataKey "url-iframe" ks
  | under "/metadata/" || under "/static/template/", ext [".html"] = Right $ Fragment path
  | ext [".bash", ".c", ".conf", ".css", ".diff", ".hs", ".html", ".js", ".json", ".jsonl", ".md", ".opml", ".patch", ".php", ".py", ".R", ".sh", ".xml", ".txt"]
  , not (under "/doc/www/" || under "/metadata/" || (under "/doc/" && ext [".html", ".pdf"])) = Right $ CodeFile path
  | ext [".html", ".pdf", ".csv", ".doc", ".docx", ".ods", ".xls", ".xlsx"] = Right $ Frame url
  | ext (videos ++ audios ++ images) = Right $ Media url
  | not ("." `T.isInfixOf` path) || "link-page" `elem` classes = Right $ Page $ if "/" `T.isSuffixOf` path then path <> "index" else path
  | otherwise = Left "unknown file type"
  where local  = "/" `T.isPrefixOf` url && not ("//" `T.isPrefixOf` url)
        path   = dropSuffix url
        under  = (`T.isPrefixOf` path)
        ext    = anySuffixT path

images, videos, audios :: [T.Text]
images = [".bmp", ".gif", ".ico", ".jpeg", ".jpg", ".png", ".svg"]
videos = [".mp4", ".webm"]
audios = [".mp3"]

-- | What to replace a pending link with, if anything. If only inline content will do, the reason is supplied.
resolve :: Monad m => Options -> Site m -> Int -> Container -> Maybe T.Text -> Inline -> Expand m (Maybe Content)
resolve options site level container onlyInline (Link attr@(ident,classes,ks) _ (target,_)) = either (\reason -> leave url reason >> return Nothing) (return . Just) =<< attempt
  where
    chain = chainOf nowKey ks
    url = absolute chain target
    allowed c = extent options /= StrictOnly || "include-strict" `elem` c
    attempt
      | not (allowed classes) = return $ Left "lazy"
      | otherwise = either (return . Left) load $ interpret attr url
    load spec
      | key spec `elem` chain = cyclic $ dropWhile (/= key spec) chain ++ [key spec]
      | otherwise = do
          loaded <- lift $ fetch site spec attr
          case onBlocks withoutMetadata <$> (loaded >>= slice spec) of
            Left reason -> return $ Left reason
            Right content
              | selfIncluding spec content -> cyclic [key spec, key spec]
              | otherwise -> insert spec content
    cyclic loop = do modify' $ \p -> p { cycles = loop : cycles p }
                     return $ Left $ "cycle: " <> T.intercalate " → " loop
    selfIncluding spec content = or [key spec == key inner | Link a@(_,c,_) _ (u,_) <- query (: []) (toBlocks content), isIncludeLink c, allowed c
                                                           , Right inner <- [interpret a $ if "#" `T.isPrefixOf` u then pathOf spec <> u else u]]

    insert spec content = do
      whole <- case source spec of Page path -> lift $ pageOf site path
                                   _         -> return Nothing
      let collapsed = "collapse" `elem` classes
          marked = onBlocks (demote level . mark (chain ++ [key spec]) (pathOf spec)) content
          present = ident `M.member` anchorIndex (Pandoc mempty $ toBlocks content)
          identified | T.null ident || present || "include-identify-not" `elem` classes = marked
                     | Inlines x <- marked = Inlines [Span (ident,["include-wrapper-block"],[]) x]
                     | Blocks  x <- marked = Blocks  [Div  (ident,["include-wrapper-block"],[]) $ sectioned x]
          result | collapsed = Blocks [Div ("",["collapse"],[]) $ sectioned $ toParagraph identified]
                 | otherwise = identified
          added = bytesOf (toParagraph result) + 2
      total <- gets ((+ added) . bytes)
      case () of
       _ | null (toBlocks content) -> return $ Left "nothing to include"
         | Just reason <- onlyInline, Blocks _ <- result -> return $ Left $ "a block, " <> reason
         | container == Closed, Blocks x <- result, any isHeader x -> return $ Left "a section, inside a table, figure, or footnote"
         | Just limit <- maxBytes options, total > limit -> return $ Left $ "would exceed the size limit (" <> tshow total <> " > " <> tshow limit <> " bytes)"
         | otherwise -> do
             report $ "expanded " <> key spec
             modify' $ \p -> p { bytes = total, changed = True }
             qualified <- maybe return (qualify $ pathOf spec) whole result
             -- If the content has the link's ID, then it inherits it; any wrapper's ID is that of the link, so was claimed by it.
             Right <$> claimIDs (key spec) ident qualified
    pathOf spec = case source spec of Page p -> p
                                      Annotation u -> fst $ splitFragment u
                                      _ -> ""
    sectioned = asSection Open
resolve _ _ _ _ _ _ = return Nothing

toBlocks, toParagraph :: Content -> [Block]
toBlocks (Inlines x) = [Plain x | not (null x)]
toBlocks (Blocks x)  = x
toParagraph (Inlines x) = [Para x | not (null x)]
toParagraph (Blocks x)  = x

onBlocks :: ([Block] -> [Block]) -> Content -> Content
onBlocks f (Blocks x)  = Blocks (f x)
onBlocks f (Inlines x) = case f [Plain x] of [Plain y] -> Inlines y
                                             y         -> Blocks y

-- | A page's own auxiliary sections are not transcluded into another page.
withoutMetadata :: [Block] -> [Block]
withoutMetadata [] = []
withoutMetadata (Header level (i,_,_) _ : rest)
  | i `elem` ["footnotes", "backlinks-section", "similars-section", "link-bibliography-section"] = withoutMetadata $ dropWhile inside rest
  where inside (Header l _ _) = l > level
        inside _              = True
withoutMetadata (b : rest) = b : withoutMetadata rest

-- | `transclude.js`: "Heading level rectification". The offset is set by the first header, and applies to all. (Never promotes.)
demote :: Int -> [Block] -> [Block]
demote level blocks = case query headerLevels blocks of
    (first:_) | offset <- level - first + 1, offset > 0 -> walk (shift offset) blocks
    _ -> blocks
  where shift offset (Header l attr text) = Header (min 6 (l + offset)) attr text
        shift _ x = x

-- * Loading: `content.js` & `annotations.js`

fetch :: Monad m => Site m -> Spec -> Attr -> m (Either T.Text Content)
fetch site spec (_,classes,ks) = case source spec of
    Page path       -> maybe (Left "no such page") (\(Pandoc _ x) -> Right $ Blocks x) <$> pageOf site path
    Fragment path   -> maybe (Left "no such fragment") (Right . Blocks) <$> fragmentOf site path
    Annotation url  -> maybe (Left "no annotation fragment") (fillTemplate (template spec) (suffix spec)) <$> annotationOf site url
    CodeFile path   -> maybe (Left "no such file") (Right . Blocks . code path) <$> textOf site path
    Frame url       -> return $ Right $ Blocks [frame url]
    Media url       -> return $ Right $ Blocks [media url]
    Remote url | Just video <- videoEmbed url -> return $ Right $ Blocks [iframe video "" "allow=\"autoplay; fullscreen; picture-in-picture\" allowfullscreen"]
               | "/" `T.isPrefixOf` url       -> return $ Right $ Blocks [frame url]
               | otherwise -> maybe (Left "an external page which is neither archived nor live") (Right . Blocks . (: []) . frame) <$> frameOf site url
  where
    code path text = CodeBlock ("",[T.toLower $ snd $ breakOnLast "." path],[]) (T.intercalate "\n" shown) :
                     [Para [Str "[File truncated due to length; see ", Link nullAttr [Str "original file"] (path,""), Str "]"] | not (null cut)]
      where (shown, cut) = splitAt 2000 $ T.lines text -- as the syntax-highlighted previews are

    frame url | any (`T.isPrefixOf` url) ["https://docs.google.com/", "https://demos.obormot.net/", "https://lesswrong.com/", "https://www.lesswrong.com/",
                                          "https://archive.org/details/"] = iframe url "" "sandbox=\"allow-scripts allow-same-origin\""
              | "http" `T.isPrefixOf` url = iframe url "" "sandbox"
              | "/static/" `T.isPrefixOf` url = iframe url "" "sandbox=\"allow-forms allow-scripts allow-same-origin allow-popups allow-popups-to-escape-sandbox\""
              | ".pdf" `T.isSuffixOf` dropSuffix url = iframe (url <> (if hasFragment url then "&" else "#") <> "view=FitH&pagemode=none") "pdf" ""
              | otherwise = iframe url "" "sandbox=\"allow-same-origin\" referrerpolicy=\"same-origin\""
    iframe url class' extra = RawBlock (Format "html") $ T.unwords $ filter (not . T.null)
      ["<iframe src=\"" <> escape url <> "\"", if T.null class' then "" else "class=\"" <> class' <> "\"", extra, "loading=\"lazy\" frameborder=\"0\"></iframe>"]
    escape = T.replace "\"" "&quot;" . T.replace "<" "&lt;" . T.replace "&" "&amp;"

    -- The caption is the annotation, which is itself a strict include. (Pandoc writes an Image of a video or audio file as <video> or <audio>.)
    media url = Figure nullAttr (Caption Nothing [Plain [caption] | "link-annotated" `elem` classes]) [Plain [Image ("",kept,sizes ++ player) [] (url,"")]]
      where
        caption = Link ("", ["include-annotation", "include-strict", "link-annotated"],
                        [("data-include-selector", ".annotation-abstract > *"), ("data-include-selector-not", ".aux-links-append"),
                         ("data-include-template", "annotation-blockquote-not")]) [Str "[caption]"] (url,"")
        kept = [c | c <- classes, not (any (`T.isPrefixOf` c) ["include", "link-", "has-", "spawns-"]), c `notElem` ["icon-not", "indicator-hook-not", "collapse", "id-not"]]
        sizes = [(k', v) | (k,k') <- [("aspect-ratio","data-aspect-ratio"), ("image-width","width"), ("image-height","height")], Just v <- [dataKey k ks]]
        player | anySuffixT (dropSuffix url) videos = [("controls","controls"), ("preload","none"), ("data-video-poster", dropSuffix url <> "-poster.jpg")]
               | anySuffixT (dropSuffix url) audios = [("controls","controls"), ("preload","none")]
               | otherwise = []

breakOnLast :: T.Text -> T.Text -> (T.Text, T.Text)
breakOnLast sep text = let parts = T.splitOn sep text in (T.intercalate sep (init parts), last parts)

videoEmbed :: T.Text -> Maybe T.Text
videoEmbed url
  | any (`T.isPrefixOf` url) ["https://www.youtube.com/watch?", "https://youtube.com/watch?"] =
      youtube =<< listToMaybe (mapMaybe (T.stripPrefix "v=") $ T.splitOn "&" $ T.drop 1 query')
  | Just ident <- T.stripPrefix "https://youtu.be/" url = youtube $ dropSuffix ident
  | Just ident <- T.stripPrefix "https://vimeo.com/" url, number <- dropSuffix ident, T.all isDigit number = Just $ "https://player.vimeo.com/video/" <> number
  | otherwise = Nothing
  where URLParts _ query' _ = splitURL url
        youtube ident = if T.length ident == 11 then Just ("https://www.youtube.com/embed/" <> ident) else Nothing

-- | Lay out the parsed fragment of an annotation like the templates in `/static/template/include/`.
fillTemplate :: T.Text -> T.Text -> [Block] -> Either T.Text Content
fillTemplate name suffix' fragment = case listToMaybe $ query titles fragment of
    Nothing -> Left "an annotation without a title"
    Just (Link (_,c,ks) text (url,_)) ->
      let titleLink = Link ("", "title-link" : [x | x <- c, x `notElem` ["link-annotated", "link-annotated-partial"]], ks) text (url,"")
          comma = if null author then [] else [Str ",", Space]
          line = [Span ("", ["data-field", "title"], []) [titleLink]]
          byline = Span ("", ["data-field", "author-date-aux"], []) authorDateAux
          separator = [Span ("",["data-field-separator"],[]) [Str ":"] | not (null abstract && null files)]
          fileIncludes = [Div ("", ["data-field", "file-includes"], []) files | not (null files)]
          stacked = Para line : [Para [byline] | not (null authorDateAux)] ++
                    [Div ("", ["data-field", "annotation-abstract"], []) abstract | not (null abstract)] ++ fileIncludes
          class' = ("", ["annotation" <> suffix'], [])
      in Right $ case name of
          "annotation-partial-inline"     -> Inlines [Span class' $ line ++ (if null authorDateAux then [] else comma ++ [byline])]
          "annotation-blockquote-not"     -> Blocks [Div class' stacked]
          "annotation-blockquote-outside" -> Blocks [BlockQuote [Div class' stacked]]
          _ -> Blocks [Div class' $ Para (line ++ (if null authorDateAux then [] else comma ++ [byline]) ++ separator) :
                                    if null abstract then fileIncludes
                                    else [BlockQuote [Div ("", ["data-field", "annotation-abstract"], []) $ abstract ++ fileIncludes]]]
    Just _ -> Left "an annotation without a title"
  where
    titles x@(Link (_,c,_) _ _) | any (`elem` c) ["link-annotated", "link-annotated-partial"] = [x]
    titles _ = []
    field c = take 1 $ query (withClass c) [b | b@(Para _) <- fragment]
    withClass c (Span (i,cs,ks) t) | c `elem` cs = [Span (i, "data-field" : cs, ks) t]
    withClass _ _ = []
    author = field "author"
    date = [Span (i,c,if any ((== "title") . fst) ks then ks else ("title", stringify t) : ks) [Str $ T.take 4 $ stringify t] | Span (i,c,ks) t <- field "date"]
    aux = [x | x@(_:_) <- map field ["link-tags", "backlinks", "similars", "link-bibliography"]]
    authorDateAux = author ++ [Space | not (null author || null date)] ++ date ++
                    [Span ("", ["aux-links-field-container"], []) $ [Space, Str "("] ++ foldr1 (\a b -> a ++ [Str ";", Space] ++ b) aux ++ [Str ")"] | not (null aux)]
    files = concat [x | Div (_,c,_) x <- fragment, "aux-links-transclude-file" `elem` c]
    abstract = thumbnailFirst $ concatMap (descriptionless . loneDiv) $ take 1 [x | BlockQuote x <- fragment]
    loneDiv [Div (_,[],_) x] = x
    loneDiv x = x
    descriptionless = concatMap $ \b -> case b of Div (_,c,_) x | "page-description-annotation" `elem` c -> x
                                                  _ -> [b]
    thumbnailFirst x = let (thumbnail, rest) = partition isThumbnail x in thumbnail ++ rest
    isThumbnail b@Figure{} = not $ null [() | Image (_,c,_) _ _ <- query (: []) b, "page-thumbnail" `elem` c]
    isThumbnail _ = False

-- * Slicing: `Transclude.sliceContentFromDocument`

slice :: Spec -> Content -> Either T.Text Content
slice spec content
  | not sliceable = Right content
  | otherwise = maybe id (select . (\s -> (firstOnly s, selectors s))) (only spec) . prune (firstOnly $ omit spec) (selectors $ omit spec) <$> part
  where
    sliceable = case source spec of CodeFile _ -> False
                                    Frame _    -> False
                                    Remote _   -> False
                                    _          -> True
    blocks = toBlocks content
    part = case anchors spec of
      [] -> Right content
      [ident] -> case locate ident blocks of
        Nothing -> Left $ "no such ID, #" <> ident
        Just (frames, found)
          | Just expanded <- context spec, not (includesBlock found), Just block <- blockContext expanded frames found -> Right $ unwrapIf block
          | otherwise -> Right $ unwrapIf found
      [start, end] -> do
        from <- if T.null start then Right blocks else maybe (Left $ "no such ID, #" <> start) Right $ fromID start blocks
        if T.null end then Right $ Blocks from else
          if start == end then Right $ Blocks [] else case untilID end from of
            (x, True)  -> Right $ Blocks x
            (_, False) | isJust (locate end blocks) -> Right $ Blocks [] -- in the wrong order
                       | otherwise -> Left $ "no such ID, #" <> end
      _ -> Left "a range of more than 2 IDs"
    unwrapIf x | not (unwrap spec) = x
    unwrapIf (Blocks [Div _ x]) = Blocks x
    unwrapIf (Blocks [BlockQuote x]) = Blocks x
    unwrapIf (Blocks [Para x]) = Inlines x
    unwrapIf (Inlines [Span _ x]) = Inlines x
    unwrapIf (Inlines [Link _ x _]) = Inlines x
    unwrapIf x = x -- a section needs no unwrapping here, as it is not an element
    -- If the target is itself an include-link of a block, then that is all the context it needs.
    includesBlock (Inlines [Link (i,c,_) _ _]) = isIncludeLink c && (any (`elem` c) ["include-block-context", "include-block-context-expanded"]
                                                                     || (not (T.null i) && "include-identify-not" `notElem` c))
    includesBlock _ = False

-- | Everything containing an element, innermost first.
data Around = Around { tagOf :: T.Text, classesOf :: [T.Text], within :: Content }

-- | `Transclude.blockContext`: the first kind of block, in this order, which contains the target & is short enough; or else the last kind found.
blockContext :: Bool -> [Around] -> Content -> Maybe Content
blockContext expanded around target = body <$> (find specific frames <|> general Nothing kinds)
  where
    frames = [Around tag c target | Just (tag, c) <- [self]] ++ around
    self = case target of Blocks (Header{} : _) -> Just ("section", [])
                          Blocks [b] -> (\e -> (tagE e, classesE e)) <$> elementB b
                          _ -> Nothing
    targetIsSection = (fst <$> self) == Just "section"
    specific frame = any (`elem` classesOf frame) ["aux-links-append", "epigraph"] || tagOf frame == "note"
    kinds = if expanded then [["figure"], ["li"], ["blockquote"], ["section"], ["p"]] else [["figure"], ["li"], ["p"], ["blockquote"], ["section"]]
    general best [] = best
    general best (kind : rest) = case closest kind <|> best of
      Just frame | T.length (T.strip $ stringify $ toBlocks $ within frame) < 250 -> Just frame
      best' -> general best' rest
    closest kind = find ((`elem` kind) . tagOf) frames <|> (if kind == ["section"] then listToMaybe (reverse frames) else Nothing) -- `.markdownBody > *`
    body frame = case within frame of
      Blocks [BlockQuote x] -> Blocks x
      Blocks (h@Header{} : x) | tagOf frame == "section", not targetIsSection -> Blocks $ h : takeWhile notHeader x
      x -> x
    notHeader Header{} = False
    notHeader _        = True

-- | Find the element with an ID. That of a header is its whole section.
locate :: T.Text -> [Block] -> Maybe ([Around], Content)
locate ident = listed []
  where
    listed _ [] = Nothing
    listed around (h@(Header level (i,c,_) text) : rest)
      | i == ident = Just (around, whole)
      | otherwise = inline inSection text <|> listed inSection section <|> listed around after
      where (section, after) = span deeper rest
            deeper (Header l _ _) = l > level
            deeper _ = True
            whole = Blocks (h : section)
            inSection = Around "section" c whole : around
    listed around (b : rest) = (if (idE <$> elementB b) == Just ident then Just (around, Blocks [b]) else inside) <|> listed around rest
      where around' = [Around (tagE e) (classesE e) (Blocks [b]) | Just e <- [elementB b]] ++ around
            inside = firstOf $ descend (\tag x -> hit $ listed (if T.null tag then around' else Around tag [] (Blocks x) : around') x) (hit . inline around') b
    inline around = firstJust $ \x -> if (idE <$> elementI x) == Just ident then Just (around, Inlines [x])
                                      else firstOf $ descendI (\tag y -> hit $ listed (Around tag [] (Blocks y) : around) y) (hit . inline around) x

firstJust :: (a -> Maybe b) -> [a] -> Maybe b
firstJust f = listToMaybe . mapMaybe f

hit :: Maybe a -> Const (First a) b
hit = Const . First

firstOf :: Const (First a) b -> Maybe a
firstOf = getFirst . getConst

-- | From an element to the end. Whatever contained the element is dissolved, keeping what follows the element inside it.
fromID :: T.Text -> [Block] -> Maybe [Block]
fromID _ [] = Nothing
fromID ident (b : rest)
  | (idE <$> elementB b) == Just ident = Just (b : rest)
  | otherwise = (++ rest) <$> inside b <|> fromID ident rest
  where
    inside x = case x of Para text  -> (: []) . Para  <$> inline text
                         Plain text -> (: []) . Plain <$> inline text
                         _ -> dissolve $ getConst $ descend (\_ y -> Const [y]) (const $ Const []) x
    dissolve parts = firstJust (\n -> (++ concat (drop (n + 1) parts)) <$> fromID ident (parts !! n)) [0 .. length parts - 1]
    inline text = let found = dropWhile (isNothing . locate ident . (: []) . Plain . (: [])) text in if null found then Nothing else Just found

-- | Up to but excluding an element, and whether it was there.
untilID :: T.Text -> [Block] -> ([Block], Bool)
untilID ident blocks = runState (cut blocks) False
  where
    cut = edit $ \e -> do done <- get
                          if done then return False else if maybe False ((== ident) . idE) e then put True >> return False else return True

-- * CSS selectors

data Element = Element { tagE :: T.Text, idE :: T.Text, classesE :: [T.Text] }

data Simple = Simple { tagS, idS :: T.Text, classesS :: [T.Text] }

-- | Rightmost first. Each is with how it relates to the one on its left: is that its parent, or any ancestor?
type Selector = [(Simple, Bool)]

-- | Tags, `.classes`, `#ids`, and any combination by descent or `>`. Anything else is unsupported.
parseSelector :: T.Text -> Maybe Selector
parseSelector text = go [] $ T.words $ T.replace ">" " > " text
  where
    go done (">" : x : rest) | not (null done) = simple x >>= \s -> go ((s, True) : done) rest
    go done (x : rest) = simple x >>= \s -> go ((s, False) : done) rest
    go done [] = if null done then Nothing else Just done
    simple x = let (tag, rest) = T.span name x in if tag == "" && rest == "" then Nothing else attributes (Simple tag "" []) $ if tag == "" && rest == "*" then "" else rest
    attributes s x = case T.uncons x of
      Nothing          -> Just s
      Just ('.', rest) -> named rest $ \value -> s { classesS = value : classesS s }
      Just ('#', rest) -> named rest $ \value -> s { idS = value }
      _                -> Nothing
    named x set = let (value, rest) = T.span name x in if T.null value then Nothing else attributes (set value) rest
    name c = isAlphaNum c || c == '-' || c == '_'

-- | Does any of these match the first element, given what contains it (innermost first)?
matches :: [Selector] -> [Element] -> Bool
matches sels path = any (`at` path) sels
  where
    at ((s, child) : more) (e : around) = fits s e && (null more || (if child then at more around else any (at more) (suffixes around)))
    at _ _ = False
    suffixes x = [drop n x | n <- [0 .. length x - 1]]
    fits s e = (T.null (tagS s) || tagS s == tagE e) && (T.null (idS s) || idS s == idE e) && all (`elem` classesE e) (classesS s)

elementB :: Block -> Maybe Element
elementB b = case b of
  Header l a _       -> attributed ("h" <> tshow l) a
  Div a _            -> attributed "div" a
  CodeBlock a _      -> attributed "pre" a
  Figure a _ _       -> attributed "figure" a
  Table a _ _ _ _ _  -> attributed "table" a
  BlockQuote [Div (_,c,_) _] | "annotation-abstract" `elem` c -> Just $ Element "blockquote" "" c
  BlockQuote _       -> plain "blockquote"
  Para _             -> plain "p"
  BulletList _       -> plain "ul"
  OrderedList _ _    -> plain "ol"
  DefinitionList _   -> plain "dl"
  _                  -> Nothing
  where plain tag = Just $ Element tag "" []

attributed :: T.Text -> Attr -> Maybe Element
attributed tag (i,c,_) = Just $ Element tag i c

elementI :: Inline -> Maybe Element
elementI x = case x of
  Span a _    -> attributed "span" a
  Link a _ _  -> attributed "a" a
  Image a _ _ -> attributed "img" a
  Code a _    -> attributed "code" a
  Emph _      -> Just $ Element "em" "" []
  Strong _    -> Just $ Element "strong" "" []
  _           -> Nothing

elementIn :: T.Text -> [Element]
elementIn ""           = []
elementIn "figcaption" = [Element "figcaption" "" ["caption-wrapper"]] -- the JS wraps captions
elementIn tag          = [Element tag "" []]

-- | Remove what matches, or only the first such element.
prune :: Bool -> [Selector] -> Content -> Content
prune _ [] content = content
prune once sels content = flip evalState False $ case content of
    Blocks x  -> Blocks <$> blocks [] x
    Inlines x -> Inlines <$> inlines [] x
  where
    blocks around  = fmap concat . mapM (\b -> visit (maybe around (: around) (elementB b)) (isJust $ elementB b) b $ \path ->
                       descend (\tag -> part $ elementIn tag ++ path) (inlines path) b)
    inlines around = fmap concat . mapM (\x -> visit (maybe around (: around) (elementI x)) (isJust $ elementI x) x $ \path ->
                       descendI (\tag -> part $ elementIn tag ++ path) (inlines path) x)
    part path x = do gone <- remove path
                     if gone then return [] else blocks path x
    visit path named _ inner = do gone <- if named then remove path else return False
                                  if gone then return [] else do x <- inner path
                                                                 return [x]
    remove path = do done <- get
                     if (once && done) || not (matches sels path) then return False else put True >> return True

-- | Keep only what matches (the outermost elements).
select :: (Bool, [Selector]) -> Content -> Content
select (once, sels) content = combine $ (if once then take 1 else id) $ case content of Blocks x -> blocks [] x
                                                                                        Inlines x -> inlines [] x
  where
    blocks around  = concatMap $ \b -> let path = maybe around (: around) (elementB b) in
                       if isJust (elementB b) && matches sels path then [Left b]
                       else getConst $ descend (\tag -> Const . blocks (elementIn tag ++ path)) (Const . inlines path) b
    inlines around = concatMap $ \x -> let path = maybe around (: around) (elementI x) in
                       if isJust (elementI x) && matches sels path then [Right x]
                       else getConst $ descendI (\tag -> Const . blocks (elementIn tag ++ path)) (Const . inlines path) x
    combine found | all isRight found = Inlines (rights found)
                  | otherwise = Blocks $ map (either id (Plain . (: []))) found

-- | Drop each element for which the test fails, & whatever is thereby emptied. It is also run on anything which is not an element.
edit :: (Maybe Element -> State s Bool) -> [Block] -> State s [Block]
edit test = blocks
  where
    blocks = fmap concat . mapM (\b -> do keep <- test (elementB b)
                                          if not keep then return [] else do b' <- descend (const blocks) inlines b
                                                                             return [b' | not (emptied b')])
    inlines = fmap concat . mapM (\x -> do keep <- test (elementI x)
                                           if not keep then return [] else (: []) <$> descendI (const blocks) inlines x)
    emptied b = case b of Para []        -> True
                          Plain []       -> True
                          BlockQuote []  -> True
                          Div _ []       -> True
                          BulletList x   -> all null x
                          OrderedList _ x -> all null x
                          _              -> False

-- * IDs

-- | A within-page link (@#foo@) from the included blocks to elsewhere on their own page must become a link to that page.
qualify :: Monad m => T.Text -> Pandoc -> Content -> Expand m Content
qualify path whole content = do
    mapM_ (\i -> report $ "unresolved #" <> i <> " in " <> path) $ query unresolved $ toBlocks content
    return $ onBlocks (walk link) content
  where
    known = anchorIndex whole
    here  = anchorIndex $ Pandoc mempty $ toBlocks content
    link (Link attr text (url,title)) | Just i <- anchor url, i `M.member` known, not (i `M.member` here) = Link attr text (path <> url, title)
    link x = x
    unresolved (Link _ _ (url,_)) | Just i <- anchor url, not (i `M.member` known) = [i]
    unresolved _ = []
    anchor url | "#" `T.isPrefixOf` url && url /= "#" = Just (T.drop 1 url)
               | otherwise = Nothing

-- | Drop each ID which is already used on the page. (Its own IDs are all claimed at the start, so they always win.) The include-link's own ID
-- is free, as the link is gone.
claimIDs :: Monad m => T.Text -> T.Text -> Content -> Expand m Content
claimIDs url free content = case content of
    Blocks x  -> Blocks  <$> (walkM block x >>= walkM inline)
    Inlines x -> Inlines <$> walkM inline x
  where
    block (Header l a x)          = (\a' -> Header l a' x)          <$> claim a
    block (Div a x)               = (`Div` x)                       <$> claim a
    block (CodeBlock a x)         = (`CodeBlock` x)                 <$> claim a
    block (Figure a c x)          = (\a' -> Figure a' c x)          <$> claim a
    block (Table a c s h b f)     = (\a' -> Table a' c s h b f)     <$> claim a
    block x                       = return x
    inline (Span a x)             = (`Span` x)                      <$> claim a
    inline (Link a x t)           = (\a' -> Link a' x t) . idNot a  <$> claim a
    inline (Image a x t)          = (\a' -> Image a' x t) . idNot a <$> claim a
    inline (Code a x)             = (`Code` x)                      <$> claim a
    inline x                      = return x
    -- so that a later compile will not give it the same automatic ID again:
    idNot (old,_,_) (new,c,ks) = (new, ["id-not" | new /= old, "id-not" `notElem` c] ++ c, ks)
    claim :: Monad m => Attr -> Expand m Attr
    claim attr@(ident,c,ks)
      | T.null ident || ident == free = return attr
      | otherwise = do
          taken <- gets (S.member ident . used)
          if taken then report ("dropped duplicate ID #" <> ident <> " from " <> url) >> return ("",c,ks)
                   else claimID ident >> return attr

-- * Traversal: the immediate parts of a block or inline. Each part which is not a block itself is given with its HTML tag.

descend :: Applicative f => (T.Text -> [Block] -> f [Block]) -> ([Inline] -> f [Inline]) -> Block -> f Block
descend f g b = case b of
    Plain x            -> Plain <$> g x
    Para x             -> Para <$> g x
    LineBlock x        -> LineBlock <$> traverse g x
    Header l a x       -> Header l a <$> g x
    Div a x            -> Div a <$> f "" x
    BlockQuote x       -> BlockQuote <$> f "" x
    BulletList x       -> BulletList <$> traverse (f "li") x
    OrderedList a x    -> OrderedList a <$> traverse (f "li") x
    DefinitionList x   -> DefinitionList <$> traverse (\(term,ds) -> (,) <$> g term <*> traverse (f "dd") ds) x
    Figure a c x       -> Figure a <$> caption c <*> f "" x
    Table a c cols (TableHead ha hr) bodies (TableFoot fa fr) ->
      (\c' hr' bodies' fr' -> Table a c' cols (TableHead ha hr') bodies' (TableFoot fa fr')) <$> caption c <*> traverse row hr <*> traverse body bodies <*> traverse row fr
    _                  -> pure b
  where
    caption (Caption short x) = Caption short <$> f "figcaption" x
    row (Row a cells) = Row a <$> traverse cell cells
    cell (Cell a align rows cols x) = Cell a align rows cols <$> f "td" x
    body (TableBody a n x y) = TableBody a n <$> traverse row x <*> traverse row y

descendI :: Applicative f => (T.Text -> [Block] -> f [Block]) -> ([Inline] -> f [Inline]) -> Inline -> f Inline
descendI f g x = case x of
  Emph t        -> Emph <$> g t
  Strong t      -> Strong <$> g t
  Underline t   -> Underline <$> g t
  Strikeout t   -> Strikeout <$> g t
  Superscript t -> Superscript <$> g t
  Subscript t   -> Subscript <$> g t
  SmallCaps t   -> SmallCaps <$> g t
  Quoted q t    -> Quoted q <$> g t
  Cite c t      -> Cite c <$> g t
  Span a t      -> Span a <$> g t
  Link a t u    -> (\t' -> Link a t' u) <$> g t
  Note b        -> Note <$> f "note" b
  _             -> pure x
