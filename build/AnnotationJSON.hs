{- AnnotationJSON.hs: serialize a finished annotation as named fields, for the popups frontend (annotations.js).
License: CC-0

An annotation used to be sent to the browser as a HTML snippet, which annotations.js took apart again by class name. The JSON has
the same contents, already apart (<https://github.com/gwern/gwern.net/issues/56>). The fields; an absent one is omitted, never null or empty:

- `title`: HTML inside the title link; `href`; `class`: a string, to be used as-is (see `titleClasses`); `data`: its `data-*` attributes,
  without the prefix
- `author`: HTML; `authorClass`: any class besides 'author' (ie. 'cite-author', for 1--2 authors)
- `date`: as precise as is known, 'YYYY[-MM[-DD]]'; the frontend chooses how much to display (eg. the year, with the rest in a tooltip)
- `tags`: HTML
- `fileSize`: `bytes` & `percentage`
- `backlinks`, `similars`, `linkBibliography`: URLs
- `abstract`, `fileIncludes`: HTML

The HTML fields come from the *finished* blocks, after every rewrite pass, so they are identical to what the HTML snippet has (eg. IDs
made unique over the whole annotation). Any block which no field accounts for is an error, rather than being silently lost. -}

{-# LANGUAGE OverloadedStrings #-}
module AnnotationJSON (AnnotationFacts(..), annotationJSON) where

import Data.Aeson (Series, pairs, (.=))
import Data.Aeson.Encoding (encodingToLazyByteString)
import qualified Data.ByteString.Lazy as LBS (toStrict)
import qualified Data.Map.Strict as M (Map, fromList, null)
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE (decodeUtf8)
import Numeric.Natural (Natural)
import Text.HTML.TagSoup (Tag(TagOpen), parseTags)
import Text.Pandoc (Block(..), Inline(..), Pandoc(..), nullMeta, runPure, writeHtml5String)

import Utils (safeHtmlWriterOptions)

-- | The fields which are plain data, & so need not be read back out of the blocks.
data AnnotationFacts = AnnotationFacts
  { factDate :: T.Text
  , factFileSize :: Maybe (Natural, Int)
  , factBacklinks, factSimilars, factBibliography :: Maybe T.Text
  }

data Field = Title T.Text T.Text T.Text (M.Map T.Text T.Text) | Author T.Text T.Text | Tags T.Text | Abstract T.Text | FileIncludes T.Text

-- | `finish` is the last pass over rendered HTML (eg. image dimensions).
annotationJSON :: (T.Text -> IO T.Text) -> AnnotationFacts -> [Block] -> IO T.Text
annotationJSON finish facts blocks = do
  fields <- mapM finishField (mapMaybe field blocks)
  let one name xs = case xs of
        []  -> Nothing
        [x] -> Just x
        _   -> error ("AnnotationJSON.annotationJSON: more than 1 " ++ name ++ " in: " ++ show blocks)
      text key = maybe mempty (key .=) . (>>= nonEmpty)
      nonEmpty t = if T.null (T.strip t) then Nothing else Just t
      titleField = case one "title" [(t,h,c,d) | Title t h c d <- fields] of
        Nothing -> error ("AnnotationJSON.annotationJSON: no title link in: " ++ show blocks)
        Just (t,h,c,d) -> "title" .= t <> "href" .= h <> "class" .= c <> (if M.null d then mempty else "data" .= d)
      authorField = case one "author" [(a,c) | Author a c <- fields] of
        Nothing -> mempty
        Just (a,c) -> text "author" (Just a) <> text "authorClass" (Just c)
      size (bytes,percentage) = M.fromList [("bytes" :: T.Text, toInteger bytes), ("percentage", toInteger percentage)]
      series :: Series
      series = titleField <> authorField
        <> text "date" (Just (factDate facts))
        <> text "tags" (one "tags" [t | Tags t <- fields])
        <> maybe mempty (("fileSize" .=) . size) (factFileSize facts)
        <> text "backlinks" (factBacklinks facts)
        <> text "similars" (factSimilars facts)
        <> text "linkBibliography" (factBibliography facts)
        <> text "abstract" (one "abstract" [t | Abstract t <- fields])
        <> text "fileIncludes" (one "fileIncludes" [t | FileIncludes t <- fields])
  pure $ TE.decodeUtf8 (LBS.toStrict (encodingToLazyByteString (pairs series))) <> "\n"
  where
    finishField x = case x of
      Title t h c d  -> (\t' -> Title t' h c d) <$> finish t
      Author a c     -> (`Author` c) <$> finish a
      Tags t         -> Tags <$> finish t
      Abstract t     -> Abstract <$> finish t
      FileIncludes t -> FileIncludes <$> finish t

field :: Block -> Maybe Field
field block = case block of
  BlockQuote body                                                  -> Just (Abstract (htmlBlocks body))
  Div (_,classes,_) body | "aux-links-transclude-file" `elem` classes -> Just (FileIncludes (htmlBlocks body))
  Para inlines -> case filter (not . blank) inlines of
    []                                -> Nothing
    [link@(Link _ label _)] | any (`elem` annotatedClasses) (linkClasses link)
                                      -> Just (titleOf link label)
    [Span (_,classes,_) body]
      | "author" `elem` classes       -> Just (Author (htmlInlines body) (T.unwords (filter (/="author") classes)))
      | "link-tags" `elem` classes    -> Just (Tags (htmlInlines body))
      | any (`elem` classes) ["date", "filesize"] -> Nothing -- in `AnnotationFacts`
    spans | any control spans         -> Nothing             -- ditto
    _                                 -> unaccounted
  _ -> unaccounted
  where
    unaccounted = error ("AnnotationJSON.field: block belongs to no field: " ++ show block)
    blank x = x `elem` [Space, SoftBreak]
    linkClasses (Link (_,classes,_) _ _) = classes
    linkClasses _ = []
    control (Span (_,classes,_) _) = any (`elem` classes) ["backlinks", "similars", "link-bibliography"]
    control _ = False

-- | These mark the title link among the blocks.
annotatedClasses :: [T.Text]
annotatedClasses = ["link-annotated", "link-annotated-partial"]

-- | The title link's classes as the frontend needs them: always 'title-link'; never `annotatedClasses`, or the title link would pop up
-- its own annotation; and 'link-live' if there is a separate URL for the iframe.
titleClasses :: Bool -> [T.Text] -> [T.Text]
titleClasses hasIframeURL classes = "title-link" : filter (`notElem` annotatedClasses) classes ++
                                    ["link-live" | hasIframeURL, "link-live" `notElem` classes]

-- The writer decides how each attribute is spelled (eg. 'doi' → 'data-doi'), so ask it instead of repeating its rules.
titleOf :: Inline -> [Inline] -> Field
titleOf link label = case [attributes | TagOpen "a" attributes <- parseTags (htmlInlines [link])] of
  (attributes:_) -> Title (htmlInlines label) (attribute "href" attributes)
                          (T.unwords (titleClasses (any ((=="data-url-iframe") . fst) attributes) (T.words (attribute "class" attributes))))
                          (M.fromList [(name,value) | (key,value) <- attributes, Just name <- [T.stripPrefix "data-" key]])
  []             -> error ("AnnotationJSON.titleOf: link not written as a link: " ++ show link)
  where attribute key = fromMaybe "" . lookup key

htmlBlocks :: [Block] -> T.Text
htmlBlocks = either (error . ("AnnotationJSON.htmlBlocks: " ++) . show) id . runPure . writeHtml5String safeHtmlWriterOptions . Pandoc nullMeta

htmlInlines :: [Inline] -> T.Text
htmlInlines = htmlBlocks . (:[]) . Plain
