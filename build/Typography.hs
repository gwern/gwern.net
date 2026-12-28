{-# LANGUAGE OverloadedStrings #-}

-- Module for typographic enhancements of text:
-- 1. add link-live (cross-domain iframe popups) & link icon classes to links: split out to LinkIcon.hs
-- 2. adding line-break tags (`<wbr>` as Unicode ZERO WIDTH SPACE) to slashes so web browsers break at slashes in text
-- 3. Adding classes to horizontal rulers (nth ruler modulo 3, allowing CSS to decorate it in a
--    cycling pattern, like `<div class="horizontal-rule-nth-1"><hr></div>`/`class="horizontal-rule-nth-2"`/`class="horizontal-rule-nth-3"`/`class="horizontal-rule-nth-1"`..., (the div wrapper is necessary because Pandoc's 'HorizontalRule' Block element supports no attributes)
--    like a repeating pattern of stars/moon/sun/stars/moon/sun... CSS can do this with :nth, but only
--    for immediate sub-children, it can't count elements *globally*, and since Pandoc nests horizontal
--    rulers and other block elements within each section, it is not possible to do the usual trick
--    like with blockquotes/lists).
-- 4. promoting unquoted blocks inside `div.abstract` to blockquotes, so Markdown authors do not
--    have to manually quote every abstract paragraph.
module Typography (abstractBlockquotesTest, completionProgressHTML, completionProgressInline, identUniquefy, linebreakingTransform, mergeSpaces,
                   rulersCycle, titlecase', titlecaseInline, titleCaseTest, titleWrap, typesetHtmlField, typesetHtmlFieldPermanent,
                   typographyTransformTemporary) where

import Control.Monad.State.Lazy (evalState, get, put, State)
import Data.Char (isAsciiLower, isAsciiUpper, isPunctuation, isSpace, toLower, toUpper)
import qualified Data.Map.Strict as M (empty, insert, lookup, Map)
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set (fromList, insert, member, union, Set)
import qualified Data.Text as T (all, append, break, breakOn, concat, drop, dropWhile, dropWhileEnd, elem, head, isPrefixOf, isSuffixOf, last, length, map,
                                 null, pack, replace, span, splitOn, strip, stripPrefix, take, takeEnd, uncons, unpack, unsnoc, zipWith, Text)
import Data.Text.Read (decimal)
import Debug.Trace (trace)

import Data.Text.Titlecase (titlecase)
import Text.Regex.TDFA (makeRegex, match, Regex)

import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Text.Pandoc (def, nullAttr, nullMeta, pandocExtensions, readerExtensions, readHtml, runPure, writeHtml5String, Attr,
                    Block(BlockQuote, CodeBlock, Div, Figure, Header, HorizontalRule, Para, Plain, RawBlock, Table), Caption(Caption), Cell(Cell),
                    Format(Format), Inline(Code, Emph, Image, LineBreak, Link, RawInline, SoftBreak, Space, Span, Str, Strong, Subscript), Pandoc(Pandoc),
                    Row(Row), TableBody(TableBody), TableFoot(TableFoot), TableHead(TableHead))
import Text.Pandoc.Shared (stringify)
import Text.Pandoc.Walk (query, walk, walkM)

import Count (countValue, nextCount, one, Count)
import LinkIcon (linkIcon)
import LinkLive (linkLive)
import Metadata.Date (dateRangeDuration)
import Metadata.HTMLStructure (closeFigureCaptions)
import Utils (errorT, parseRawAllClean, replaceMany, safeHtmlWriterOptions, sed, toHTML, tshow)

import qualified Config.Misc as CM (currentYear)
import qualified Config.Typography as C (completionMap, cycleCount, dateSuffix, lowercaseUnicode, surnameFalsePositivesWhiteList, titlecaseCommonErrors,
                                         titleCaseTestCases)

-- if typesetting an 'ephemeral' string which will be used now but not forever, use this. Otherwise, if reformatting a permanent string for long-term use & storage, use 'typesetHtmlFieldPermanent'. The latter will avoid doing things like hardwiring the current year.
typesetHtmlField :: T.Text -> T.Text
typesetHtmlField "" = ""
typesetHtmlField arg = typesetHtmlFieldPermanent False arg

typesetHtmlFieldPermanent :: Bool -> T.Text -> T.Text
typesetHtmlFieldPermanent _        "" = ""
typesetHtmlFieldPermanent permanent t = let fieldPandocMaybe = runPure $ readHtml def{readerExtensions = pandocExtensions} (closeFigureCaptions t) in
                        case fieldPandocMaybe of
                          Left errr -> errorT $ "Typography.typesetHtmlField: string failed to read as Pandoc AST from HTML via Pandoc, erroring out! : " <> t <> tshow errr
                          Right fieldPandoc -> let (Pandoc _ fieldPandoc') = (if permanent then typographyTransformPermanent else typographyTransformTemporary) fieldPandoc in
                                               let compiledHTML = runPure $ writeHtml5String safeHtmlWriterOptions (Pandoc nullMeta fieldPandoc') in
                                                 case compiledHTML of
                                                   Right fieldHtml -> fieldHtml
                                                   Left errors     -> error $ "Typography.typesetHtmlField: string failed from Pandoc AST to HTML via Pandoc, erroring out! original input: " ++ show t ++ "; errors: " ++ show errors

-- run time-bound passes which should not be stored permanently, but only used to generate outputs (which will be replaced eventually); currently this pass runs only the date-range/duration subscripts, but theoretically could include others like the inflation-adjustment.
typographyTransformTemporary :: Pandoc -> Pandoc
typographyTransformTemporary = let year = CM.currentYear in parseRawAllClean . walk (dateRangeDuration year) . -- ensure 'citefyInline' gets to run first in 'typographyTransformPermanent':
                                                typographyTransformPermanent

-- subset of transforms which are safe to store permanently eg. in the metadata database, and which won't change (this excludes primarily the date-range duration adjuster, which by definition will change every year; this doesn't need to exclude the inflation adjuster, because it is not included in the set of typography transforms, although perhaps it should be?)
typographyTransformPermanent :: Pandoc -> Pandoc
typographyTransformPermanent = let year = CM.currentYear in
                        walk figureCaptionLinebreak .
                        parseRawAllClean . -- clean up all spans/divs introduced by the finished rewrites
                        walk (linkLive . linkIcon) .
                        walk mergeSpaces .
                        linebreakingTransform .
                        walk mergeBlockquotes . -- must run after abstractBlockquotes has rewritten any mixed abstracts
                        walk abstractBlockquotes .
                        rulersCycle C.cycleCount .
                        walk (citefyInline year) .
                        walk figureCaptionLinebreak .
                        walk mergeSpaces .
                        walk texLogotypeInline . -- before mergeSpaces combines words; never rewrite HTML attributes or Code
                        parseRawAllClean -- clean up all anonymous or empty spans/divs so we have a clean AST to rewrite


-- merge successive blockquotes as probably just the common typo of omitting a blank '>' separate line; there are no legitimate usecases for two immediate but separate blockquotes, since those would always have some sort of wrapper, intermediate text, actually be one blockquote, etc
-- EXPERIMENTAL: we have tracing on for now to see in the Gwern.net corpus if there are any legitimate examples, or illegitimate ones to fix.
-- mergeBlockquotes :: [Block] -> [Block]
-- mergeBlockquotes []                                   = []
-- mergeBlockquotes (BlockQuote a : BlockQuote b : rest) = mergeBlockquotes (BlockQuote (a ++ b) : rest)
-- mergeBlockquotes (x : rest)                           = x : mergeBlockquotes rest
mergeBlockquotes :: [Block] -> [Block]
mergeBlockquotes []                                   = []
mergeBlockquotes (BlockQuote a : BlockQuote b : rest) =
    let endA   = T.takeEnd 80 $ T.replace "\n" " " $ stringify a
        startB = T.take    80 $ T.replace "\n" " " $ stringify b
    in  trace (T.unpack ("mergeBlockquotes: merging adjacent blockquotes at: …" <> endA <> "  ⇒  " <> startB <> "…")) -- OK: `Debug.Trace` takes a `String`
              (mergeBlockquotes (BlockQuote (a ++ b) : rest))
mergeBlockquotes (x : rest)                           = x : mergeBlockquotes rest

linebreakingTransform :: Pandoc -> Pandoc
linebreakingTransform = walk (breakSlashes . breakEquals)

-- Mark up TeX names in ordinary text, not raw HTML strings: the latter corrupts
-- quoted title/alt attributes. Retain surrounding punctuation (eg. "TeX," or
-- "(LaTeX)") without matching unrelated words such as "TeXbook".
texLogotypeInline :: Inline -> Inline
texLogotypeInline original@(Str text) = findLogo logos
 where
  (leading, word) = T.span isPunctuation text
  logos = [("LaTeX", Span ("", ["logotype-latex"], [])
              [Str "L", Span ("", ["logotype-latex-a"], []) [Str "a"],
               Str "T", Span ("", ["logotype-latex-e"], []) [Str "e"], Str "X"]),
           ("TeX", Span ("", ["logotype-tex"], []) [Str "T", Subscript [Str "e"], Str "X"])]
  findLogo [] = original
  findLogo ((name, logo):rest) = case T.stripPrefix name word of
    Just suffix | T.null suffix || isPunctuation (T.head suffix) ->
      case [Str leading | not $ T.null leading] ++ [logo] ++ [Str suffix | not $ T.null suffix] of
        [inline] -> inline
        inlines  -> Span nullAttr inlines
    _ -> findLogo rest
texLogotypeInline original = original

-- Allow the source Markdown for abstracts to be written as ordinary block content:
--
-- ~~~{.Markdown}
-- <div class="abstract">
-- Background.
--
-- Methods.
-- </div>
-- ~~~
--
-- instead of requiring every paragraph/list/etc. to be manually written as a Markdown blockquote.
-- (This is surprisingly toilsome and risky, as abstracts will be repeatedly edited indefinitely,
-- and often broken up into smaller paragraphs, leading to split blockquotes or '>' leakage.)
--
-- We preserve existing top-level BlockQuote children and wrap each consecutive run of unquoted
-- top-level blocks in a BlockQuote, which keeps the rewrite idempotent and avoids generating one
-- blockquote per paragraph for the common multi-paragraph abstract case.
--
-- If you do *not* want the blockquote, use `div.abstract-small` to skip the wrapper addition.
abstractBlockquotes :: Block -> Block
abstractBlockquotes (Div attr@(_, classes, _) blocks)
  | "abstract" `elem` classes = Div attr (wrapNonBlockquotes blocks)
  where
    wrapNonBlockquotes :: [Block] -> [Block]
    wrapNonBlockquotes = go []
      where
        go []      []                        = []
        go pending []                        = [BlockQuote (reverse pending)]
        go pending (x@(BlockQuote _) : rest) = flush pending ++ (x : go [] rest)
        go pending (x : rest)                = go (x : pending) rest

        flush []      = []
        flush pending = [BlockQuote (reverse pending)]
abstractBlockquotes x = x
abstractBlockquotesTest :: [(Pandoc, Pandoc)]
abstractBlockquotesTest = filter (uncurry (/=))
  [ (typographyTransformPermanent abstractBlockquoteInput, abstractBlockquoteExpected)
  , (typographyTransformPermanent abstractBlockquoteExpected, abstractBlockquoteExpected)
  , (typographyTransformPermanent nonAbstractInput, nonAbstractInput)
  ]
  where
    abstractBlockquoteInput = Pandoc nullMeta
      [ Div ("", ["abstract"], [])
        [ Para [Str "A."]
        , Para [Str "B."]
        , BlockQuote [Para [Str "Already quoted (1)."]]
        , Para [Str "1."]
        ]
      ]

    abstractBlockquoteExpected = Pandoc nullMeta
      [ Div ("", ["abstract"], [])
        [ BlockQuote
          [ Para [Str "A."]
          , Para [Str "B."]
          , Para [Str "Already quoted (1)."]
          , Para [Str "1."]]
        ]
      ]

    nonAbstractInput = Pandoc nullMeta
      [ Div ("", ["not-abstract"], [])
        [ Para [Str "A."]
        , Para [Str "3."]
        ]
      ]

-- Pandoc breaks up strings as much as possible, like [Str "ABC", Space, "notation"], which makes it impossible to match on them, so we remove Space
mergeSpaces :: [Inline] -> [Inline]
mergeSpaces []                         = []
mergeSpaces (Str x:Str y:xs)           = mergeSpaces (Str (x`T.append`y) : xs)
mergeSpaces (Space:Str x:Space:xs)     = mergeSpaces (Str (" "`T.append`x`T.append`" "):xs)
mergeSpaces (Space:Str x:xs)           = mergeSpaces (Str (" "`T.append`x):xs)
mergeSpaces (Str x:Space:xs)           = mergeSpaces (Str (x`T.append`" "):xs)
mergeSpaces (Str "":xs)                = mergeSpaces xs
mergeSpaces (Str x:SoftBreak:Str y:xs) = mergeSpaces (Str (x`T.append`" "`T.append`y):xs)
mergeSpaces (SoftBreak:Str x:xs)       = mergeSpaces (Str (" "`T.append`x):xs)
mergeSpaces (SoftBreak:xs)             = mergeSpaces (Space:xs)
mergeSpaces (x:xs)                     = x:mergeSpaces xs
-- TODO: add unit-tests as the logic gets increasingly tricky
citefyInline :: Int -> Inline -> Inline
citefyInline year x@(Str s) = let rewrite = go s in if [Str s] == rewrite then x else Span nullAttr rewrite
  where
    go :: T.Text -> [Inline]
    go "" = []
    go a = let matched'' = match citefyRegexMultiple a :: [[T.Text]]
               matched'  = match citefyRegexDouble a :: [[T.Text]]
               matched   = match citefyRegexSingle a :: [[T.Text]]
               matchAll  = matched'' ++ matched' ++ matched
           in if null matchAll then [Str a] -- no citation anywhere
              else
                case head matchAll of
                  []      -> [Str a]
                  [_]     -> [Str a]
                  [_, _]  -> [Str a]
                  [_,_,_] -> [Str a]
                  (fullMatch:first:second:third:_) ->
                    let
                        citeYear = case decimal third :: Either String (Int, T.Text) of
                                     Left   _    -> 0
                                     Right (y,_) -> y
                    in
                      if citeYear > year+3 || -- sanity-check the cite year: generally, a citation can't be for more than 2 years ahead: ie on 31 December 2020, a paper may well have an official date anywhere in 2021, but it would be *highly* unusual for it to be pushed all the way out to 2022 (only the most sluggish of periodicals like annual reviews might do that), so ≥2023 *should* be right out. If we have a 'year' bigger than that, it is probably a false positive, eg. 'Atari 2600' is a video game console and not a paper published by Dr. Atari 6 centuries hence.
                         sed "^.* & " "" first `elem` C.surnameFalsePositivesWhiteList then -- dates like "January 2020" are false positives, although unfortunately there are real surnames like 'May', where 'May 2020' is just ambiguous and this will have a false negative.
                        [Str a]
                      else
                        (case T.splitOn fullMatch a of
                              (before:after) ->
                                if not (T.null $ T.concat after) && T.head (T.concat after) `elem` ['-', '—', '–'] then [Str a] else -- bail out if we may be splitting a date-range or other dash construct
                                [citefyInline year $ Str before] ++ -- NOTE: work around greedy regex
                                    [Span ("", ["cite"], []) ((if T.strip second == "" then
                                                                 -- the easy single/double author case (we only mess with the date, nothing else)
                                                                 [Span ("", ["cite-author"], []) [Str $ T.replace " " " " first]] -- condense with NARROW NO-BREAK SPACE; this is like using THIN SPACE + WORD JOINER?
                                                                 -- et-al case: different span class to select on, stash the et al joiner in a span to suppress:
                                                                 else Span ("", ["cite-author-plural"], [("title","et al")]) [Str first] :
                                                                       [Span ("", ["cite-joiner"], []) [Str $ " " `T.append` T.replace " " " " (T.strip second) `T.append` " "]]) ++
                                                              [Span ("", ["cite-date"], []) [Str third]])
                                    ] ++
                                    go (T.concat after)
                              err -> error $ "Typography.citefyInline: splitting the 'fullMatch' into 'before'/'after' failed, even though a match should be guaranteed by here, and that should never happen. Arguments: " ++ show err ++ " : " ++ show fullMatch ++ " : " ++ show matchAll ++ " : " ++ show a
                        )
citefyInline _ x = x

citefyRegexSingle, citefyRegexDouble, citefyRegexMultiple :: Regex
citefyRegexSingle = makeRegex ("([A-Z][" `T.append`  C.lowercaseUnicode `T.append`  "-]?[A-Z]?[" `T.append`  C.lowercaseUnicode `T.append`  "-]+)([    \8203]+)" `T.append` C.dateSuffix :: T.Text) -- match one-author citations like "Foo 2020" or "Foo 2020a"; we avoid using [:punct:] to avoid matching on en-dashes in date ranges; need to also handle mixed-case like 'McDermot'
citefyRegexDouble = makeRegex ("([A-Z][" `T.append`  C.lowercaseUnicode `T.append`  "-]?[A-Z]?[" `T.append`  C.lowercaseUnicode `T.append`  "-]+[    \8203]+&[    \8203]+[A-Z][a-z-]+)([    \8203]+)" `T.append` C.dateSuffix :: T.Text) -- match two-author citations like "Foo & Bar 2020"
citefyRegexMultiple = makeRegex ("([A-Z][" `T.append`  C.lowercaseUnicode `T.append`  "-]?[A-Z]?[" `T.append`  C.lowercaseUnicode `T.append`  "-]+)([    \8203]+[Ee]t[    \8203][Aa]l[    \8203]+)" `T.append` C.dateSuffix :: T.Text)

-------------------------------------------

-- add '<wbr>'/ZERO WIDTH SPACE/'\8203' (https://developer.mozilla.org/en-US/docs/Web/HTML/Element/wbr) HTML element to inline uses of forward slashes, such as in lists, to tell Chrome to linebreak there (see https://gwern.net/lorem#inline-formatting in Chrome for examples of how its linebreaking is incompetent, sadly). THIN SPACE is '\8202'.
--
-- WARNING: this will affect link texts like '[AC/DC](!W)', so make sure you do the rewrite after
-- the interwiki and any passes which insert inline HTML - right now 'breakSlashes' tests for
-- possible HTML and bails out to avoid damaging it.
breakSlashes :: Block -> Block
breakSlashes = id
-- skip CodeBlock/RawBlock: enabling line-breaking on slashes there is a bad idea or not possible:
-- breakSlashes x@CodeBlock{}  = x
-- breakSlashes x@RawBlock{}   = x
-- breakSlashes (Header a b c) = Header a b $ topDown breakSlashesInline c
-- breakSlashes x@Table{}      = x -- should we do slashing here too or is that unnecessary / actually a bad idea? Generally, table contents shouldn't be linebreaking... right?
-- breakSlashes x = topDown breakSlashesInline x
-- breakSlashesInline, breakSlashesPlusHairSpaces :: Inline -> Inline
-- breakSlashesInline x@Code{}  = x
-- breakSlashesInline (Link e ((Code a x):f) g)               = Link e ((Code a $ T.replace "/" "/\8202" x):f) g -- we normally would not break inside Code at all because the risk of breaking copy-paste is too great, even with the copy-paste listener sanitizing things. However, for a very simple case of Code-inside-Link (eg. directory paths), this *should* be safe...?
-- breakSlashesInline (Link a [Str ss] (t,"")) = if ss == t then
--                                                 -- if an autolink like '<https://example.com>' which
--                                                 -- converts to 'Link () [Str "https://example.com"]
--                                                 -- ("https://example.com","")' or '[Para [Link
--                                                 -- ("",["uri"],[]) [Str "https://www.example.com"]
--                                                 -- ("https://www.example.com","")]]' (NOTE: we
--                                                 -- cannot rely on there being a "uri" class), then
--                                                 -- we mark it up as Code and skip it:
--                                                  addClass "uri" $ Link a [Code nullAttr ss] (t,"")
--                                                 else
--                                                  Link a (walk breakSlashesPlusHairSpaces [Str ss]) (t,"")
-- breakSlashesInline (Link a ss ts) = Link a (walk breakSlashesPlusHairSpaces ss) ts
-- breakSlashesInline x@(Str s) = if T.any (\t -> t=='/' && not (t=='<' || t=='>' || t ==' ' || t == '\8202')) s then -- things get tricky if we mess around with raw HTML, so we bail out for anything that even *looks* like it might be HTML tags & has '<>' or a HAIR SPACE or ZERO WIDTH SPACE already
--                                  Str (T.replace "\8202\8202" "\8202" $ T.replace " /\8202 " " / " $ T.replace " /\8202" " /" $ T.replace "/\8202 " "/ " $ -- fix redundant \8202s to make HTML source nicer to read; 2 cleanup substitutions is easier than using a full regexp rewrite
--                                                    T.replace "/" "/\8202" s) else x
-- breakSlashesInline x = x
-- -- the link-underlining hack, using drop-shadows, causes many problems with characters like slashes
-- -- 'eating' nearby characters; a phrase like "A/B testing" is not usually a problem because the
-- -- slash is properly kerned, but inside a link, the '/' will eat at 'B' and other characters where
-- -- the top-left comes close to the top of the slash. (NOTE: We may be able to drop this someday if
-- -- CSS support for underlining with skip-ink ever solidifies.)
-- --
-- -- The usual solution is to insert a HAIR SPACE or THIN SPACE. Here, we descend inside Link nodes to
-- -- their Str to add both <wbr> (line-breaking is still an issue AFAIK) and HAIR SPACE (THIN SPACE
-- -- proved to be too much).
-- breakSlashesPlusHairSpaces x@(Str s) = if T.any (\t -> t=='/' && not (t=='<' || t=='>' || t =='\8202')) s then
--                                  Str (T.replace " /\8202 " " / " $ T.replace " /\8202" " /" $ T.replace "/\8202 " "/ " $
--                                                    T.replace "/" "\8202/\8202" s) else x
-- breakSlashesPlusHairSpaces x = x

breakEquals :: Block -> Block
breakEquals = id
-- breakEquals x@CodeBlock{} = x
-- breakEquals x@RawBlock{}  = x
-- breakEquals x@Header{}    = x
-- breakEquals x@Table{}     = x
-- breakEquals x = walk breakEqualsInline x
-- breakEqualsInline :: Inline -> Inline
-- breakEqualsInline (Str s) = Str $ T.pack $ sed "([=≠])([a-zA-Z0-9])" " \\1 \\2" $ T.unpack s
-- breakEqualsInline x = x

-------------------------------------------

-- Annotate body horizontal rulers with a div-class based on global count: '<div class="horizontal-rule-nth-1"> /
-- <hr> / </div>' / '<div class="horizontal-rule-nth-2"> / <hr> / </div>' / '<div class="horizontal-rule-nth-3"> /
-- <hr> / </div>' etc. (cycling). Allows CSS decoration of "every second ruler" or "every fourth
-- ruler" etc. I use it for cycling rulers in 3 levels, similar to the rest of Gwern.net's visual
-- design.
--
-- Generalized versions for arbitrary Inline/Block types using generic programming:
-- https://groups.google.com/g/pandoc-discuss/c/x1IXyfC2tfU/m/sXnHU7DIAgAJ (not currently necessary,
-- but worth noting should I need to number anything in the future).
---
-- (NOTE: As a rewrite pass, this does not affect the horizontal ruler in the endnotes section, nor
-- any horizontal rulers in the outer HTML document.)
-- Store the next class number directly, so even a very long document never overflows.
rulersCycle :: Count -> Pandoc -> Pandoc
rulersCycle cycleLength doc = evalState (walkM addHrNth doc) one
 where addHrNth :: Block -> State Count Block
       addHrNth (Div (_, ["horizontal-rule-nth-1"], _) [Div _ [x]]) = return x
       addHrNth x@(Div (_, ["horizontal-rule-nth-1"], _) _) = return x
       addHrNth x@(Div (_, ["horizontal-rule-nth-2"], _) _) = return x
       addHrNth x@(Div (_, ["horizontal-rule-nth-3"], _) _) = return x
       addHrNth HorizontalRule = do
         nth <- get
         put $ if nth == cycleLength then one else nextCount nth
         let nthClass = "horizontal-rule-nth-" <> tshow (countValue nth)
         return $ Div ("", [nthClass], []) [HorizontalRule]
       addHrNth x = return x

-- Give repeated link IDs unused "-n" suffixes in generated annotations, directories,
-- and bibliographies. Reserve all original IDs before walking: [foo, foo, foo-2]
-- must become [foo, foo-3, foo-2]. Non-link anchors take precedence, so a citation
-- cannot steal a heading/image/span/table ID. Keep the first link ID otherwise;
-- leave destinations, other attributes, and non-link anchors unchanged.
-- Do not use this on ordinary content pages, whose duplicate citations should
-- still be reported for editorial repair. Raw HTML IDs are reserved, not rewritten.
identUniquefy :: Pandoc -> Pandoc
identUniquefy doc = evalState (walkM addIdentNth doc) (protected, M.empty)
 where protected = Set.fromList $ query nonLinkInlineIDs doc ++ query blockIDs doc
       reserved = Set.union protected $ Set.fromList $ query linkIDs doc
       addIdentNth :: Inline -> State (Set.Set T.Text, M.Map T.Text Int) Inline
       addIdentNth x@(Link ("",_,_) _ _) = return x
       addIdentNth x@(Link (ident,classes,kvs) label target) = do
         (used, next) <- get
         if not (ident `Set.member` used)
           then do put (Set.insert ident used, next)
                   return x
           else do let start = fromMaybe 2 $ M.lookup ident next
                       available n = let candidate = ident `T.append` "-" `T.append` tshow n
                                     in if candidate `Set.member` reserved || candidate `Set.member` used
                                          then available (n + 1)
                                          else (candidate, n + 1)
                       (fresh, following) = available start
                   put (Set.insert fresh used, M.insert ident following next)
                   return $ Link (fresh,classes,kvs) label target
       addIdentNth x = return x

       attrIDs :: Attr -> [T.Text]
       attrIDs (ident,_,_) = [ident | not (T.null ident)]
       linkIDs :: Inline -> [T.Text]
       linkIDs (Link attr _ _) = attrIDs attr
       linkIDs _ = []
       nonLinkInlineIDs :: Inline -> [T.Text]
       nonLinkInlineIDs (Code attr _) = attrIDs attr
       nonLinkInlineIDs (Image attr _ _) = attrIDs attr
       nonLinkInlineIDs (Span attr _) = attrIDs attr
       nonLinkInlineIDs (RawInline (Format "html") html) = rawIDs html
       nonLinkInlineIDs _ = []
       blockIDs :: Block -> [T.Text]
       blockIDs (Header _ attr _) = attrIDs attr
       blockIDs (CodeBlock attr _) = attrIDs attr
       blockIDs (Div attr _) = attrIDs attr
       blockIDs (Figure attr _ _) = attrIDs attr
       blockIDs (Table attr _ _ (TableHead headAttr headRows) bodies (TableFoot footAttr footRows)) =
         concatMap attrIDs [attr,headAttr,footAttr] ++ concatMap rowIDs (headRows ++ footRows) ++
         concatMap (\(TableBody bodyAttr _ rows cells) -> attrIDs bodyAttr ++ concatMap rowIDs (rows ++ cells)) bodies
       blockIDs (RawBlock (Format "html") html) = rawIDs html
       blockIDs _ = []
       rowIDs (Row attr cells) = attrIDs attr ++ concatMap (\(Cell cellAttr _ _ _ _) -> attrIDs cellAttr) cells
       rawIDs html = [ident | TagOpen _ attrs <- parseTags html,
                             (key,ident) <- attrs, T.map toLower key == "id", not (T.null ident)]

-- rewrite a string (presumably an annotation title) into a mixed-case 'title case'
-- https://en.wikipedia.org/wiki/Title_case as we expect from headlines/titles
--
-- uses <https://hackage.haskell.org/package/titlecase>
--
-- TODO (2022-02-16): This wrapper function exists to temporarily work around `titlecase`'s lack of hyphen
-- handling: <https://github.com/peti/titlecase/issues/5>. We crudely just uppercase every lowercase
-- letter after a hyphen, not bothering with skipping prepositions/conjunctions/particles/etc.
-- Hopefully titlecase will do better and we can remove this.
titlecase' :: T.Text -> T.Text
titlecase' "" = ""
titlecase' t = let s  = T.unpack t -- NOTE: `String` up to here: the `titlecase` library is `String`-only, so its 2 pre-passes are too -- OK: the `titlecase` library is `String`-only
                   t' = T.pack $ titlecase $ capitalizeAfterApostrophe $ capitalizeAfterHyphen s s -- OK: the `titlecase` library is `String`-only
  -- WORKAROUND (<=2022-09-30): `titlecase` <=1.0.1 strips leading/trailing whitespace <https://github.com/peti/titlecase/issues/7>, so we restore it.
  -- Expires: fixed in 1.0.2, which Cabal uses, but bare `runghc` still gets Ubuntu 24.04's 1.0.1. So restore only what is missing; delete once 1.0.1 is gone.
                   t'' = if T.head t == ' ' && T.take 1 t' /= " " then " " <> t' else t'
                   t''' = if T.last t == ' ' && T.takeEnd 1 t'' /= " " then t'' <> " " else t''
             in cleanTitlecase $ restoreGreek t $ restoreHtmlTags t t'''

-- A Greek letter in a title is a symbol, & its capital is another symbol or looks Latin: 'β-Cell', not 'Β-Cell'; 'α-Klotho', not 'Α-Klotho'.
restoreGreek :: T.Text -> T.Text -> T.Text
restoreGreek original titled
  | T.length original == T.length titled = T.zipWith (\o c -> if o >= 'α' && o <= 'ω' then o else c) original titled
  | otherwise = titled

-- Title-casing treats inline HTML as prose, & mangles attributes: `<span class="date-range" title="The date">` → `<span Class="Date-Range" Title="The Date">`.
-- Changing case cannot add, remove, or reorder tags, so we put back each tag of the original verbatim, by position.
restoreHtmlTags :: T.Text -> T.Text -> T.Text
restoreHtmlTags original titled
  | length originals == length titleds = T.concat $ zipWith (\(_,tag) (text,_) -> text <> tag) originals titleds
  | otherwise = titled
  where originals = splitHtmlTags original
        titleds   = splitHtmlTags titled

-- Split into pairs of text & the HTML tag following it (empty for the last pair). A '<' which does not open a complete tag ('_p_ < 0.05', '<3') is text.
splitHtmlTags :: T.Text -> [(T.Text, T.Text)]
splitHtmlTags = go ""
  where
    go before t = let (a, b) = T.breakOn "<" t
                      before' = before <> a in
                    if T.null b then [(before', "")] else
                      case tagLength b of
                        Just n  -> (before', T.take n b) : go "" (T.drop n b)
                        Nothing -> go (before' <> "<") (T.drop 1 b)
    tagLength b = case T.uncons (T.drop 1 b) of
                    Just (c, _) | isAsciiLower c || isAsciiUpper c || c == '/' -> tagEnd 1 (T.drop 1 b)
                    _ -> Nothing
    -- a '>' inside a quoted attribute value does not close the tag:
    tagEnd :: Int -> T.Text -> Maybe Int
    tagEnd n t = let (a, b) = T.break (\c -> c == '>' || c == '"' || c == '\'') t
                     n' = n + T.length a + 1 in
                   case T.uncons b of
                     Nothing       -> Nothing
                     Just ('>', _) -> Just n'
                     Just (q, b')  -> let (value, rest) = T.break (== q) b' in
                                        if T.null rest then Nothing else tagEnd (n' + T.length value + 1) (T.drop 1 rest)

-- HACK: repair inline HTML which was already mangled in the input (eg. a title title-cased & saved before `restoreHtmlTags` existed).
cleanTitlecase :: T.Text -> T.Text
cleanTitlecase = replaceMany C.titlecaseCommonErrors . T.replace "Class=" "class=" -- first: the rules all assume a lowercase `class=`

capitalizeAfterHyphen :: String -> String -> String
capitalizeAfterHyphen _ "" = ""
capitalizeAfterHyphen t s = case break (\c -> c == '-' || c == '—' || c == '[' || c == '(') s of
     (before, '-':after) ->
         before ++ "-" ++ capitalizeFirst (capitalizeAfterHyphen t after)
     (before, '—':after) ->
         before ++ "—" ++ capitalizeFirst (capitalizeAfterHyphen t after)
     (before, '[':after) ->
         before ++ "[" ++ capitalizeFirst (capitalizeAfterHyphen t after)
     (before, '(':after) ->
         before ++ "(" ++ capitalizeFirst (capitalizeAfterHyphen t after)
     (before, [])        -> before
     _                   -> error $ "Typography.capitalizeAfterHyphen: case failed to match although that should be impossible: " ++ s ++ " ; original: " ++ t
   where
     capitalizeFirst []     = []
     capitalizeFirst (x:xs) = toUpper x : xs

-- Handles capitalization after an apostrophe.
-- The function uses pattern matching to identify different scenarios and apply the appropriate capitalization.
-- The patterns are as follows:
--
-- 1. When an apostrophe is followed by "s" at the end of the string, it leaves the "s" lowercase,
-- as it is likely denoting possession.
-- 2. When an apostrophe is followed by "s" and then another character, it checks if the next character is a space or punctuation.
-- If it is, it leaves the "s" lowercase; otherwise, it capitalizes it.
-- 3. When an apostrophe is followed by "t" (for "n't" contractions), it leaves the "t" lowercase.
-- 5. When an apostrophe is followed by any character, it capitalizes the character after the apostrophe.
-- 5. When there is no apostrophe in the string, it simply returns the original string.
capitalizeAfterApostrophe :: String -> String
capitalizeAfterApostrophe "" = ""
capitalizeAfterApostrophe s = case break (`elem` ("'‘\"“"::String)) s of
    (before, punctuation:"s")             -> before ++ [punctuation] ++ "s"
    (before, punctuation:'s':after@(x:_)) -> if null before || isSpace (last before)
                                             then before ++ [punctuation] ++ "S" ++ capitalizeAfterApostrophe after else
                                               if isSpace x || isPunctuation x
                                               then before ++ [punctuation] ++ 's' : capitalizeFirst (capitalizeAfterApostrophe after)
                                               else before ++ [punctuation] ++ 'S' : capitalizeFirst (capitalizeAfterApostrophe after)
    (before, punctuation:'t':after)       -> before ++ [punctuation] ++ 't' : capitalizeAfterApostrophe after  -- New case for "n't" contractions
    (before, punctuation:after)           -> before ++ [punctuation] ++ capitalizeFirst (capitalizeAfterApostrophe after)
    (before, [])                          -> before
  where
    -- Capitalizes the first character of a string.
    capitalizeFirst []     = []
    capitalizeFirst (x:xs) = toUpper x : xs

titleCaseTest :: [(T.Text, T.Text)]
titleCaseTest = filter (\(original,expected) -> titlecase' original /= expected) C.titleCaseTestCases

-- lift `titlecase'` to Inline so it can be walked, such as in Headers
titlecaseInline :: Inline -> Inline
titlecaseInline (Str s) = Str $ titlecase' s
titlecaseInline       x = x

-- double-quote a title only if it is not italicized, indicating a book title:
titleWrap :: T.Text -> T.Text
titleWrap "" = error "Typography.titleWrap: called on an empty title, this should never happen!"
titleWrap t = let t' = titlecase' t in if "<em>" `T.isPrefixOf` t && "</em>" `T.isSuffixOf` t then t' else "“" <> t' <> "”"

-- Split house-style figure captions: **Figure 1**: _Summary._ Explanation.
-- Pandoc 3 stores the visible caption in Caption's [Block], independently of
-- its optional short caption and the Image's alternative text. HTML figures
-- usually have Caption Nothing [Plain ...]; other stages may use Para.
-- Use real paragraphs: a <br> inside a <p> leaves the explanation in the
-- first paragraph, which the site's CSS renders in bold.
figureCaptionLinebreak :: Block -> Block
figureCaptionLinebreak (Figure attr (Caption short blocks) body) =
  Figure attr (Caption short (splitFirst blocks)) body
  where
    splitFirst (Plain xs : rest) = splitCaption (Plain xs) xs ++ rest
    splitFirst (Para  xs : rest) = splitCaption (Para  xs) xs ++ rest
    splitFirst blocks' = blocks'

    splitCaption _ xs@(label@(Strong _) : following)
      | null (query captionBreak xs)
      , (separator, summary@(Emph _) : after) <- span captionSeparator following
      , (punctuation, remainder) <- captionPunctuation after
      , sentenceEnd (summary : punctuation)
      , startsWithSpace remainder
      , description@(_ : _) <- trimSpace remainder
      , not (startsWithEmphasis description) =
          [Para (label : separator ++ [summary] ++ punctuation), Para description]
    splitCaption original _ = [original]

    -- Do not mistake **Figure 1**: (_a_) ... for a summary.
    captionSeparator Space = True
    captionSeparator SoftBreak = True
    captionSeparator (Str text) = T.all (\c -> isSpace c || c == ':') text
    captionSeparator _ = False

    -- Keep external sentence punctuation with the summary, even after
    -- mergeSpaces has coalesced it with the following description.
    captionPunctuation (Str text : rest) =
      let (punctuation, remainder) = T.span (`T.elem` ".!?…’”)]}") text
      in ([Str punctuation | not (T.null punctuation)],
          [Str remainder | not (T.null remainder)] ++ rest)
    captionPunctuation rest = ([], rest)

    -- Italicized panel labels and work titles are not sentence summaries:
    -- **Figure 4**: _People's Daily_ Reports on ... must stay together.
    sentenceEnd = endsSentence . stringify
      where
        endsSentence text = case T.unsnoc (T.dropWhileEnd (`T.elem` "’”)]}") text) of
          Just (_, c) -> c `T.elem` ".!?…"
          Nothing -> False

    captionBreak :: Inline -> [()]
    captionBreak LineBreak = [()]
    captionBreak (RawInline (Format "html") html) =
      [() | TagOpen tag _ <- parseTags html, T.map toLower tag == ("br" :: T.Text)]
    captionBreak _ = []

    startsWithSpace (Space : _) = True
    startsWithSpace (SoftBreak : _) = True
    startsWithSpace (Str text : _) = not (T.null text) && isSpace (T.head text)
    startsWithSpace _ = False

    trimSpace (Space : rest) = trimSpace rest
    trimSpace (SoftBreak : rest) = trimSpace rest
    trimSpace (Str text : rest) = let text' = T.dropWhile isSpace text in
      if T.null text' then trimSpace rest else Str text' : rest
    trimSpace rest = rest

    startsWithEmphasis (Strong _ : _) = True
    startsWithEmphasis (Emph _ : _) = True
    startsWithEmphasis _ = False
figureCaptionLinebreak x = x

----

-- Ordinal scale visualization: turn a given string describing 'completion status', of various levels, into a HTML span element which has the class '.completion-status' and encodes the percentage 0–100% as a data-attribute.
-- eg 'finished' → '<span class="completion-status" data-progress-percentage="100">finished</span>'.
-- This could be useful for denoting how finished a page is, where one is in reading through a page, how large a collapse's abstract is compared to the full abstract, progress on individual tasks in a todo or reading list, etc.
-- They can be stylized in various ways in Unicode or with icons, like using line-drawing or circles filled in clockwise. The data-attribute encodes the full range, so one is not limited to a few arbitrarily-chosen levels like '0, 0.25, 0.5, 0.75, 1'.
-- Supported completion ranges: essay completion status; subjective confidence calibration
-- If the string input is not found in the `completionMap` and it parses as an integer, it will be used as-is.
completionProgressHTML :: T.Text -> T.Text
completionProgressHTML "" = error "Typography.completionProgressHTML: passed an empty string, that should never happen!"
completionProgressHTML status = toHTML $ completionProgressInline status
completionProgressInline :: T.Text -> Inline
completionProgressInline "" = error "Typography.completionProgressInline: passed an empty string, that should never happen!"
completionProgressInline status =
  case lookup status C.completionMap of
   Nothing -> case decimal status :: Either String (Integer, T.Text) of
     Right (n, "") | n <= 100 -> completionProgressSpan (tshow n) status
     _ -> error $ "Typography.completionProgressInline: expected a named status or decimal percentage 0–100, got " ++ show status
   Just value -> completionProgressSpan value status

-- Testing: covered through completionProgressInline in Test.
completionProgressSpan :: T.Text -> T.Text -> Inline
completionProgressSpan "" s = error $ "Typography.completionProgressSpan: passed empty string as one of two arguments, that should never happen. The non-empty argument was: " ++ show s
completionProgressSpan n "" = error $ "Typography.completionProgressSpan: passed empty string as one of two arguments, that should never happen. The non-empty argument was: " ++ show n
completionProgressSpan n s  = Span ("", ["completion-status"], [("progress-percentage", n)]) [Str s]
