-- A Gwern.net module for writing out annotations of my writings off-site as standalone pages on Gwern.net, in the 'blog/' subdirectory.
--
-- The pages are generated as Markdown at compile-time like the tag-directory pages, and simply statically transclude a specified annotation.
-- They are similar to the `/ref/` annotation lookups in spirit, but intended to act more like normal browsable essays, including having a `/blog/index` that readers can go to or monitor, and remove some of the need for /note/ or appendixes.
-- This should be called in </static/build/app/hakyll.hs> to update the blog entries before running the main compilation.
--
-- Background & design rationale: The 'blog' annotation-transclusion pages address a long-standing problem in the Gwern.net paradigm: it is not easy to add in 'small' or 'one-off' blog-like writings.
-- A top-level essay involves a lot of metadata & formatting, and also tends to imply a certain level of commitment: it must be named, given a stable permanent URL, summarized, formatted, updated, etc. Meanwhile, several of my most popular writings have been long comments on LW/HN/Reddit/etc, which I simply wrote as one-offs.
-- I have found that turning them into (relatively) lightweight annotations has been a good way to store copies of them for local search, and makes linking to them a lot more useful, as they accumulate backlinks, can now be embedded for similar-links, get mirrored by the local-archive system, and so on. So storing all such off-site writings as annotations is attractive.
-- But annotations have their own drawbacks: they are not easily findable or linkable. A regular reader has no idea where to find a list of these annotations, and if they have one in mind, the only URLs they would find are tag-directory section indexes, which are both unstable (the tag might change at any moment) and come with a huge overhead in terms of loading an entire tag-directory page. (Given our problems with making sure transclusion doesn't cause the page to jump around, a link to a section might not even work as far as a reader can tell!)
--
-- The `/ref/$ID` feature inspires an alternative: since these off-site writings have to get a unique manual ID to avoid them all being named 'gwern-YYYY', we can simply exploit those useful IDs to create a standalone page for each one, nested in a `/blog/YYYY/` directory to indicate their lower status; and then each standalone page simply injects the annotation body as a standard Pandoc raw-HTML snippet .
-- So any time an off-site comment gets saved as an annotation in the natural course of site maintenance, it automatically shows up as a lightweight 'blog' essay. If a LW.com comment at $URL gets saved as an annotation with an ID like `gwern-2025-drl-scaling` (defined in the miscellaneous key-value field like `[("id","gwern-2025-drl-scaling")]`), then a page will be created at <https://gwern.net/blog/2025/drl-scaling> which simply does a `[]($URL){.include-annotation)`, in effect. And this page will be nice to read, linkable, findable via <https://gwern.net/blog/index>, can be edited into a proper full essay, etc.
--
-- And since the annotation is written separately from the /blog/ shell, strictly speaking, there is nothing barring a 'recursive' blog post: one just writes a '/blog/20xx/foo' annotation... which then creates itself. This allows for true standalone blog pages.
--
-- For multi-user websites, the obvious extension is to split by author-ID (cf. <https://gwern.net/blog/2024/multiuser-wiki>).

{-# LANGUAGE OverloadedStrings #-}
module Blog (writeOutBlogEntries, generateBlogLink, annotation2Markdown) where

import Numeric.Natural (Natural)
import Data.Char (isAlphaNum, isControl, toLower)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL (toStrict)
import Data.Text.Encoding (decodeUtf8)
import qualified Metadata.Misc as Misc
import Control.Monad (when, unless)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as M (toList, filterWithKey)
import qualified Data.Text as T
import Text.Pandoc (writerExtensions, writeMarkdown, def, nullMeta, runPure, Block(BulletList, Header, Para, Div), Inline(Link, Str, Strong, RawInline), Format(Format), Pandoc(Pandoc))
import Text.HTML.TagSoup (Tag(TagOpen, TagClose, TagText), parseTags, innerText, renderTagsOptions, renderOptions, optMinimize)
import Text.HTML.TagSoup.Tree (TagTree(TagBranch, TagLeaf), tagTree, flattenTree)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)

import Metadata.Date (isDate, isYear)
import Count (lengthRange, mkCount, naturalLimit, queryLimit)
import LinkID (metadataItem2ID)
import LinkMetadata (sortByDatePublished)
import LinkMetadataTypes (Metadata, MetadataList, MetadataItem, MetadataFields(..), checkedMetadataFields, Path)
import Typography (titlecase')
import Unique (isUniqueList)
import Utils (errorT, tshow, markdownExtensions, writeUpdatedFile, printRed, delete, printGreen, truncateString, toMarkdownFromHTML, isHTMLVoidTag, balancedHTMLFragment, escapeBareAmpersands)
import qualified Config.Misc as C (cd, currentYear, author, authorL, currentYearS, lastYearS)

prefix :: String
prefix   = "blog"
authorID, authorU :: T.Text
authorID = C.authorL
authorU  = C.author
lengthMin, lengthMax, titleMax :: Natural
(lengthMin, lengthMax) = lengthRange "blog body" 600 25000 -- at this many reader-visible characters (see 'visibleText'), should probably be split out to a standalone essay
titleMax = 51 -- chosen empirically based on what lengths seem to trigger line-wrapping when transcluded on /index in Firefox/Chromium in my Google Pixel 9 smartphone

writeOutBlogEntries :: Metadata -> IO ()
writeOutBlogEntries md =
  do let writings = filterForAuthoredAnnotations md

     when (null writings) $ error "Blog.writeOutBlogEntries: no blog posts found‽"

     let writingsTooLong = filter (\(_,(_,_,_,_,_,_,abst)) -> T.compareLength (visibleText abst) (naturalLimit lengthMax) == GT) writings
     unless (null writingsTooLong) $ do printRed ("Blog.writeOutBlogEntries.writingsTooLong: these " <> tshow (length writingsTooLong) <> " blog posts are getting rather long. Consider turning them into regular top-level pages?")
                                        print $ map (\(path,(title,_,_,_,_,_,abst)) -> (path, title, T.length (visibleText abst))) writingsTooLong

     let dates = map (\(_,(_,_,dc,_,_,_,_)) -> dc) writings
     let badDates = filter (\x -> T.length x /= 10) dates
     let badEntries = filter (\(_,(_,_,dc,_,_,_,_)) -> dc `elem` badDates) writings -- O(n) OK: malformed dates only; normally empty
     unless (null badDates) $ error $ "Blog.writeOutBlogEntries: invalid dates of blog posts detected; bad dates were: " ++ show badDates ++ "; entries: " ++ show badEntries
     let badTitles =  filter (\(_,(t,_,_,_,_,_,_)) -> fromIntegral (T.length t) > titleMax ) writings
     unless (null badTitles) $ printRed $ "Blog.writeOutBlogEntries: warning, entry title awkwardly long, please prune down: " <> tshow badTitles

     let idents = map (uncurry (metadataItem2ID md)) writings
     let identsInvalid = filter (not . checkIdent) idents
     unless (null identsInvalid) $ error $ "Blog.writeOutBlogEntries: invalid IDs which can’t be turned into good /blog/YYYY/slug paths. Offending entries: " ++ show identsInvalid ++ ". Expected format: 'gwern-YYYY/slug' or 'gwern-YYYY-slug'. All IDs: " ++ show (zip idents writings)

     -- Construct paths like 'blog/YYYY/slug.md' regardless of input ID format
     let paths = isUniqueList $ map (\ident ->
                                        let rest = T.drop (T.length authorID + 1) ident -- "YYYY/slug" or "YYYY-slug"
                                            year = T.take 4 rest                     -- "YYYY"
                                            separator = T.take 1 (T.drop 4 rest)     -- "/" or "-" or ""
                                            slug = T.drop 5 rest                     -- "slug" or ""
                                        -- Validate parsed components (partially redundant with checkIdent but good safety)
                                        in if not (isYear year) then errorT $ "Blog.writeOutBlogEntries: Invalid year '"<>year<>"' parsed from ID '" <> ident <> "'"
                                           else if separator /= "/" && separator /= "-" then errorT $ "Blog.writeOutBlogEntries: Invalid separator '"<>separator<>"' after year in ID '" <> ident <> "'. Expected '/' or '-'."
                                           else if T.null slug then errorT $ "Blog.writeOutBlogEntries: Empty slug parsed from ID '" <> ident <> "'"
                                           else if not (T.all (\c -> isAlphaNum c || c=='-') slug) then errorT $ "Blog.writeOutBlogEntries: Invalid characters in slug '"<>slug<>"' parsed from ID '" <> ident <> "'"
                                           -- Construct the consistent output path:
                                           else "blog/" <> year <> "/" <> slug <> ".md" -- Always "blog/YYYY/slug.md"
                                     )
                 idents

     let targets = zipWith (\a (b,c) -> (a, b, c)) paths writings :: [(T.Text, Path, MetadataItem)]
     C.cd
     mapM_ writeOutBlogEntry targets
     printGreen "Wrote out individual /blog/YYYY/slug.md entries."

     generateDirectoryBlog targets
     printGreen "Wrote /blog/index.md."

     generateDirectoryBlogSimplified targets
     printGreen "Wrote /blog/newest.md."

-- Checks if an ID is valid for blog post generation.
-- Expects format 'gwern-YYYY/slug' OR 'gwern-YYYY-slug'
checkIdent :: T.Text -> Bool
checkIdent "" = False
checkIdent ident
  | T.length ident < (T.length authorID + 1 + 4 + 1 + 1) = False -- Minimum length for 'gwern-YYYY?s'
  | T.length ident > 47 = False -- Arbitrary upper limit, set by "gwern-2025-you-could-have-invented-transformers"
  -- Check prefix and overall structure
  | authorID `T.isPrefixOf` ident &&
    (let rest = T.drop (T.length authorID + 1) ident -- "YYYY/slug" or "YYYY-slug"
         year = T.take 4 rest                     -- "YYYY"
         separator = T.take 1 (T.drop 4 rest)     -- "/" or "-" or ""
         slug = T.drop 5 rest                     -- "slug" or ""
     in -- Check Year:
        year /= "" && isYear year && year >= "2009" && year < tshow (C.currentYear+1) &&
        -- Check Separator: Must be '-' or '/'
        (separator == "/" || separator == "-") &&
        -- Check Slug: Must exist and have valid characters
        not (T.null slug) && T.all (\c -> isAlphaNum c || c=='-') slug
    ) = True
  | otherwise = False

-- | The text a reader actually sees: tags, attributes (image URLs, alt text, classes) and entity
-- spellings are dropped, so a post with many figures is not counted as 'long' for its markup alone.
-- Captions are kept, being displayed text.
visibleText :: T.Text -> T.Text
visibleText = innerText . parseTags

filterForAuthoredAnnotations :: Metadata -> MetadataList
filterForAuthoredAnnotations md =
  M.toList $ M.filterWithKey (\url (_,aut,_,_,_,_,abst) ->
                                 (T.head url /= '/' || "/blog/" `T.isPrefixOf` url) &&
                                 not ("/index" `T.isSuffixOf` url) &&
                                  authorU `T.isPrefixOf` aut &&
                                  T.compareLength abst (naturalLimit lengthMin) == GT)
  md

writeOutBlogEntry :: (T.Text, Path, MetadataItem) -> IO ()
writeOutBlogEntry (path, p,mi) = do
    let filepath = T.unpack path -- OK: a file, to be written
    createDirectoryIfMissing True (takeDirectory filepath)
    writeUpdatedFile prefix filepath $ annotation2Markdown p mi

-- Require the checked GTX keys before emitting the page metadata. Keep the
-- established scalar styles for ordinary values, including unquoted dates.
data BlogFrontMatter = BlogFrontMatter
  { blogFields :: MetadataFields Misc.Misc T.Text
  , blogBacklink :: Bool
  }

-- JSON strings are also double-quoted YAML scalars. Escape YAML's additional
-- line separators, which would otherwise be folded by some readers.
quoted :: T.Text -> T.Text
quoted = T.replace "\x85" "\\u0085" . T.replace "\x2028" "\\u2028" .
         T.replace "\x2029" "\\u2029" . decodeUtf8 . BL.toStrict . encode

renderFrontMatter :: BlogFrontMatter -> [T.Text]
renderFrontMatter front =
  let fields = blogFields front
      get k d = fromMaybe d (lookup k (Misc.pairs (itemKVs fields)))
      title = titlecase' (itemTitle fields)
      multiline c = isControl c || c `elem` ['\x2028','\x2029']
      titleScalar | T.any multiline title = quoted title
                  | otherwise = "'" <> T.replace "'" "''" title <> "'"
      -- These values normally start with "Gwern" or "/". A colon or
      -- comment delimiter can change their meaning even in the middle.
      plain value
        | any (`T.isPrefixOf` value) [authorU,"/"], value == T.strip value
        , not (T.any (\c -> multiline c || c == ':' || c == '\\') value)
        , not (" #" `T.isInfixOf` value) = value
        | otherwise = quoted value
      dateScalar date | T.null date || isDate date || date == "N/A" = date
                      | otherwise = quoted date
      optional key encoder = [key <> ": " <> encoder v | let v = get key "", not (T.null v)]
  in [ "---"
     , "title: " <> titleScalar
     , "author: " <> plain (itemAuthor fields)
     , "description: " <> quoted (get "description" "N/A")
     ] ++ optional "thumbnail" plain ++ optional "thumbnail-text" quoted ++
     [ "created: " <> dateScalar (publishedOn fields)
     , "modified: " <> dateScalar (addedOrModifiedOn fields)
     , "status: " <> get "status" "finished"
     , "importance: " <> get "importance" "N/A"
     , "confidence: " <> get "confidence" "log"
     , "css-extension: " <> get "css-extension" "dropcaps-de-zs toc-not"
     , if blogBacklink front then "backlink: True" else "backlink: False"
     , "..."
     , ""
     ]

annotation2Markdown :: Path -> MetadataItem -> T.Text
annotation2Markdown url item =
  let fields = either errorT id (checkedMetadataFields item)
      front = BlogFrontMatter fields ("/" `T.isPrefixOf` url)
      abst = itemAbstract fields
  in T.unlines $ renderFrontMatter front ++
       -- GTX abstracts are HTML. Reading them as Markdown first treats indented
       -- list/blockquote content as code, and literal asterisks as emphasis.
       T.lines (toMarkdownFromHTML abst) ++ [
       "```{=HTML}"
       , "<div class='text-center' id='return-to-blog-index-link'>[<a href='/blog/index' class='link-page link-tag directory-indexes-upwards link-annotated-not' data-link-icon='arrow-up-left' data-link-icon-type='svg' rel='tag' title='Link to blog directory'>Return to blog index</a>]</div>"
       , "```"
       ]

generateDirectoryBlog :: [(T.Text, Path, MetadataItem)] -> IO ()
generateDirectoryBlog targets = do
  when (null targets) $ error "generateDirectory.generateDirectoryBlog: no blog entries found! This should be impossible."
  let sortedPosts = sortByDatePublished $ map (\(fp, origPath, mi) -> ("/" <> delete ".md" fp, mi, origPath)) targets
  when (null sortedPosts) $ error "generateDirectory.generateDirectoryBlog: sortedPosts is empty, processing failed."

  let lastEntryDate = (\(_,(_,_,date,_,_,_,_),_) -> date) $ head sortedPosts
  let sectionLinksByYear = generateBlogLinksByYears sortedPosts
  let sectionTranscludesByYear = generateBlogTranscludes (zip (True : repeat False) sortedPosts)

  let header = T.unlines ["---", "title: Blog Posts"
                       , "description: 'Index of my shorter or off-site writings, presented as annotations. (Sorted in reverse chronological order.)'"
                       , "created: 2009-01-27"
                       , "modified: " <> lastEntryDate
                       , "status: finished"
                       , "importance: 0"
                       , "confidence: log"
                       , "css-extension: dropcaps-not toc-not"
                       , "backlink: False"
                       , "placeholder: True"
                       , "index: True"
                       , "...\n"
                       , "Reverse-chronological index of my short-form writings (including off-site):\n"]

  let blogSectionTransclude = Header 1 ("", [], []) [Str "View Full Posts"]
  let document = Pandoc nullMeta (sectionLinksByYear ++ [blogSectionTransclude] ++ sectionTranscludesByYear)
  let p = runPure $ writeMarkdown def{writerExtensions = markdownExtensions} document

  case p of
    Left e   -> printRed (tshow e)
    Right p' -> do let contentsNew = header `T.append` p'
                   writeUpdatedFile "directory" "blog/index.md" contentsNew

generateBlogLinksByYears :: [(Path, MetadataItem, Path)] -> [Block]
generateBlogLinksByYears sortedPosts = let years = nubOrd $ map (\(_, (_,_,dc,_,_,_,_), _) -> T.take 4 dc) sortedPosts
                                           -- NOTE: top level headers for a more balanced look, because <h1> is indented to the right
                                       in concatMap (\y -> Header 1 (y,[],[]) [Str y] : [generateBlogLinksByYear y]) years
  where
    generateBlogLinksByYear :: T.Text -> Block
    generateBlogLinksByYear year = let hits = filter (\(_, (_,_,dc,_,_,_,_), _) -> year `T.isPrefixOf` dc) sortedPosts
                                       list = BulletList $ map generateBlogLink hits
                                   in if year == C.currentYearS then Div ("year-current",[],[]) [list]
                                      else if year == C.lastYearS then Div ("year-last",[],[]) [list]
                                           else list

generateBlogLink :: (Path, MetadataItem, Path) -> [Block]
generateBlogLink (urlPath, (tle,_,dc,_,_,_,_), _) =
  let link = Link (dc, ["icon-not"], [("data-include-selector-not", "#return-to-blog-index-link")]) -- "link-annotated-not",
                                      [RawInline (Format "html") (escapeBareAmpersands $ truncateBlogTitle $ titlecase' tle)] (urlPath,"")
      mm = T.take 2 $ T.drop 5 dc --- "YYYY-MM-DD" → "MM-DD" → "MM"
      dd = T.drop 8 dc --- "YYYY-MM-DD" → "DD"
  in [Para [Strong [link],
            -- append the MM-DD dates as low-priority parentheticals (since YYYY is covered in the section headers); include WORD JOINER for nicer line-breaking of the MM-DD as a whole.
            Str (" (" <> mm <> "\8288-" <> dd <> ")")]]

-- A title is HTML, so neither tag bytes nor entity spellings belong in the
-- length budget. Keep the old plain-text cutoff, but cut only text leaves;
-- retained formatting branches always keep their closing tags. Title links
-- lose their anchor wrapper because this label already sits inside a link.
truncateBlogTitle :: T.Text -> T.Text
truncateBlogTitle title
  -- Do not let a permissive HTML parser discard an angle-wrapped URL or an
  -- unfinished tag. Ambiguous fragments are displayed as literal text.
  | not (balancedHTMLFragment title) || any ambiguousName tags =
      render [TagLeaf (TagText (if fits title then title else truncateString titleLimit title))]
  | visibleShort && not hasLink = title
  | visibleShort = render tree
  | otherwise = render (snd (takeText (T.length shortened - 1) tree)) <> "…"
  where
    -- HTML tag names are case-insensitive; TagSoup.Tree pairing is not.
    tags = parseTags title
    original = tagTree $ map lowerTag tags
    lowerTag (TagOpen name attrs) = TagOpen (T.map toLower name) attrs
    lowerTag (TagClose name) = TagClose (T.map toLower name)
    lowerTag tag = tag
    -- TagSoup can balance <https://example.org/> as a self-closing "https:"
    -- element. Colons in these names are URI syntax, not title formatting.
    ambiguousName (TagOpen name _) = T.any (== ':') name
    ambiguousName _ = False
    visible = innerText $ flattenTree original
    titleLimit = fromMaybe (error "Blog title limit must be positive") (mkCount 70)
    fits text = T.compareLength text (queryLimit titleLimit) /= GT
    visibleShort = fits visible
    shortened = truncateString titleLimit visible
    hasLink = any isLink $ flattenTree original
    isLink (TagOpen name _) = T.map toLower name == "a"
    isLink _ = False
    tree = concatMap unlink original
    unlink (TagBranch name attrs children)
      | T.map toLower name == "a" = concatMap unlink children
      | otherwise = [TagBranch name attrs (concatMap unlink children)]
    unlink leaf = [leaf]
    render = renderTagsOptions renderOptions{optMinimize = isHTMLVoidTag} . flattenTree

    takeText :: Int -> [TagTree T.Text] -> (Int, [TagTree T.Text])
    takeText remaining [] = (remaining, [])
    takeText remaining _ | remaining <= 0 = (0, [])
    takeText remaining (TagLeaf (TagText text) : rest) =
      let prefixText = T.take remaining text
          (left, following) = takeText (remaining - T.length prefixText) rest
      in (left, TagLeaf (TagText prefixText) : following)
    takeText remaining (TagBranch name attrs children : rest) =
      let (afterChildren, keptChildren) = takeText remaining children
          (left, following) = takeText afterChildren rest
      in (left, TagBranch name attrs keptChildren : following)
    takeText remaining (leaf : rest) =
      let (left, following) = takeText remaining rest
      in (left, leaf : following)

generateBlogTranscludes :: [(Bool, (Path, MetadataItem, Path))] -> [Block]
generateBlogTranscludes sortedPostsWithBool = let years = nubOrd $ map (\(_, (_, (_,_,dc,_,_,_,_), _)) -> T.take 4 dc) sortedPostsWithBool
                                       in concatMap (\y -> Header 2 ("transclude-" <> y,[],[]) [Str y] : [generateBlogTranscludesByYear y]) years
  where
    generateBlogTranscludesByYear :: T.Text -> Block
    generateBlogTranscludesByYear year = let hits = filter (\(_, (_,(_,_,dc,_,_,_,_), _)) -> year `T.isPrefixOf` dc) sortedPostsWithBool
                                       in Div ("",["collapse"],[]) $ concatMap generateBlogTransclude hits

generateBlogTransclude :: (Bool, (Path, MetadataItem, Path)) -> [Block]
generateBlogTransclude (firstp, (urlPath, (tle,_,_,_,_,_,_), _)) =
  let link = Link (""
                  , ["id-not", "link-annotated-not", "icon-not", "include-content"]++ (if firstp then ["include-even-when-collapsed"] else [])
                  , [("data-include-selector-not", "#return-to-blog-index-link")])
                                      [RawInline (Format "html") (escapeBareAmpersands $ titlecase' tle)] (urlPath,"")
  in [Para [Strong [link]]]

generateDirectoryBlogSimplified :: [(T.Text, Path, MetadataItem)] -> IO ()
generateDirectoryBlogSimplified [] = error "Blog.generateDirectoryBlogSimplified: passed no blog posts, which is impossible!"
generateDirectoryBlogSimplified items =
  do let items' = take 29 $ sortByDatePublished $ map (\(fp, u, mi) -> (fp,mi,u)) items
     when (null items') $ error "Blog.generateDirectoryBlogSimplified: items' list is empty after sorting/taking."

     let lastEntryDate = (\(_,(_,_,date,_,_,_,_),_) -> date) $ head items'
     let header = T.unlines ["---", "title: Recent Blog Posts"
                          , "description: 'Index of my most recent longer off-site writings, presented as annotations. (Sorted in reverse chronological order. Intended for transclusion onto the homepage index.)'"
                          , "created: 2009-01-27", "modified: " <> lastEntryDate
                          , "status: finished", "importance: 0", "confidence: log", "css-extension: dropcaps-de-zs"
                          , "backlink: False", "placeholder: False", "index: True"
                          , "...\n"]
     let body = Div ("newest-list",["columns"],[]) [
           BulletList (
               map (\(f, (tle, _, _, _, _, _, _), u) ->
                   [Para [Link ("",["link-modified-recently-not", "icon-not"],[]) -- "link-annotated-not",
                        [RawInline (Format "html") (escapeBareAmpersands $ titlecase' tle)]
                        ("/" <> delete ".md" f, if T.head u == '/' then "" else "Original URL: <" <> u <> ">")]]) items' ++
                [ [Para [Link ("",["link-modified-recently-not", "link-annotated-not", "icon-not"],[]) [Str "[…]"] ("/blog/index", "Full index of blog entries.")]] ]
               )
             ]
     let document = Pandoc nullMeta [body]
     let p = runPure $ writeMarkdown def{writerExtensions = markdownExtensions} document
     case p of
       Left e   -> printRed (tshow e)
       Right p' -> do let contentsNew = header `T.append` p'
                      writeUpdatedFile "directory" "blog/newest.md" contentsNew

