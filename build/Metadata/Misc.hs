{-# LANGUAGE OverloadedStrings #-}
-- The on-disk representation is still an ordered association list. Only
-- checked fields can be serialized. Raw parsing is separate so the exact
-- editor can replace or remove a bad entry without losing its neighbours.
module Metadata.Misc (doiValue, entry, fromPairs, importanceValid, invertValue, keys, pair, pairs, parseMisc, parseRaw, render, validHTML, Entry, Misc) where

import Control.Monad (unless, when)
import Data.Char (isAlphaNum, isControl, isDigit, isSpace)
import Data.List (partition)
import Data.Maybe (isJust, listToMaybe)
import qualified Data.Text as T (all, any, breakOn, drop, isInfixOf, isPrefixOf, isSuffixOf, length, null, pack, splitOn, strip, stripPrefix, toLower, unpack,
                                 unwords, words, Text)
import Text.Read (readEither)

import Boundary (isURIT, readMaybeT, tshow, unEscapeT)
import Metadata.Calendar (parseDate, renderDate, PartialDate)
import Metadata.HTMLStructure (balancedHTMLFragment, invalidURL, invalidURLAttributes)
import Metadata.ID (isValidID)
import qualified ShowParser as P (list, pair, parseAll, string)
import URLParts (dropFragment)

import Config.FileExtension (imageURLExtensions)
import qualified Config.Metadata.Misc as C (badDOIPrefixes, badDOISubstrings, confidenceDisplay, parseLabel, statusDisplay, yamlValidCssExtensions, Confidence,
                                            Status)

type Pair = (T.Text,T.Text)
newtype Misc = Misc [Entry] deriving (Eq, Show)

-- Keep the constructors private. An Entry cannot contain an unknown key
-- or bypass its own parser. A Misc also enforces rules across keys.
data Entry = Identifier T.Text | DOI T.Text
           | Title T.Text | Description T.Text | Note T.Text
           | Created PartialDate | Modified (Maybe PartialDate)
           | Status C.Status | Confidence C.Confidence | Importance (Maybe Int)
           | CSS T.Text | Invert Bool | Backlink Bool | Placeholder Bool | Index Bool
           | Thumbnail T.Text | ThumbnailText T.Text | ThumbnailCSS T.Text
  deriving (Eq, Show)

pair :: Entry -> Pair
pair e = case e of
  Identifier x    -> ("id",x)
  DOI x           -> ("doi",x)
  Title x         -> ("title",x)
  Description x   -> ("description",x)
  Note x          -> ("note",x)
  Created d       -> ("created",renderDate d)
  Modified d      -> ("modified",maybe "N/A" renderDate d)
  Status x        -> ("status",fst (C.statusDisplay x))
  Confidence x    -> ("confidence",fst (C.confidenceDisplay x))
  Importance n    -> ("importance",maybe "N/A" tshow n)
  CSS x           -> ("css-extension",x)
  Invert b        -> ("invert",tshow b)
  Backlink b      -> ("backlink",tshow b)
  Placeholder b   -> ("placeholder",tshow b)
  Index b         -> ("index",tshow b)
  Thumbnail x     -> ("thumbnail",x)
  ThumbnailText x -> ("thumbnail-text",x)
  ThumbnailCSS x  -> ("thumbnail-css",x)

pairs :: Misc -> [Pair]
pairs (Misc xs) = map pair xs

render :: Misc -> T.Text
render (Misc []) = ""
render m = tshow (pairs m)

invertValue :: Misc -> Maybe Bool
invertValue (Misc xs) = listToMaybe [b | Invert b <- xs]

doiValue :: Misc -> Maybe T.Text
doiValue (Misc xs) = listToMaybe [d | DOI d <- xs]

-- Site policy for DOI names, not an attempt to verify registration. Preserve
-- case and additional slashes in the suffix. Historical short registrant
-- numbers are accepted. Prefixes such as "doi:" belong to source importers.
validDOI :: T.Text -> Bool
validDOI value = case T.stripPrefix "10." value of
  Nothing -> False
  Just rest ->
    let (registrant,suffix) = T.breakOn "/" rest
    in all (\part -> not (T.null part) && T.all isDigit part) (T.splitOn "." registrant)
       && T.length suffix > 1 && not (T.any isSpace value)
       && not (any (`T.isInfixOf` value) C.badDOISubstrings)
       && not (any (`T.isPrefixOf` value) C.badDOIPrefixes)

-- Match page metadata without converting unbounded input to a machine Int.
importanceValid :: T.Text -> Bool
importanceValid = isJust . parseImportance

parseImportance :: T.Text -> Maybe (Maybe Int)
parseImportance "N/A" = Just Nothing
parseImportance value
  | T.all isDigit value, Just n <- readMaybeT value, n <= 10 = Just (Just (fromInteger n))
  | otherwise = Nothing

-- TagSoup sees a Markdown autolink as a start tag. Shield complete URL
-- literals only for the balance check. Never change the stored HTML or
-- skip URL attribute validation on the original string.
validHTML :: T.Text -> Bool
validHTML s = null (invalidURLAttributes s) && balancedHTMLFragment (shield s)
  where
    shield input = case T.breakOn "<http" input of
      (_, "") -> input
      (before,rest) ->
        let (url,end) = T.breakOn ">" (T.drop 1 rest)
        in if not (T.null end) && any (`T.isPrefixOf` url) ["https://","http://"] && isURIT url
           then before <> url <> shield (T.drop 1 end)
           else before <> "<" <> shield (T.drop 1 rest)

validThumbnail :: T.Text -> Bool
validThumbnail path =
  let local t = case T.stripPrefix "/" t of
        Just body -> all (`notElem` ["",".",".."]) (T.splitOn "/" body)
                     && not (T.any (\c -> isControl c || c == '\\') body)
        Nothing -> False
      file = dropFragment path
  in not (invalidURL path) && not (T.any (== '?') path)
     && local file && local (unEscapeT file)
     && any (`T.isSuffixOf` T.toLower file) (imageURLExtensions :: [T.Text])

type Parser = T.Text -> Maybe Entry

parsers :: [(T.Text,Parser)]
parsers =
  [ ("id", check isValidID Identifier)
  , ("doi", check validDOI DOI)
  , ("title", html Title)
  , ("description", html Description)
  , ("note", Just . Note) -- plain text, supported by the exact editor
  , ("created", fmap Created . date)
  , ("modified", \x -> if x == "N/A" then Just (Modified Nothing) else Modified . Just <$> date x)
  , ("status", fmap Status . C.parseLabel C.statusDisplay)
  , ("confidence", fmap Confidence . C.parseLabel C.confidenceDisplay)
  , ("importance", importance)
  , ("css-extension", classes (`elem` C.yamlValidCssExtensions) CSS)
  , ("invert", flag Invert)
  , ("backlink", flag Backlink)
  , ("placeholder", flag Placeholder)
  , ("index", flag Index)
  , ("thumbnail", check validThumbnail Thumbnail)
  , ("thumbnail-text", html ThumbnailText)
  , ("thumbnail-css", classes (T.all (\c -> isAlphaNum c || c == '-' || c == '_')) ThumbnailCSS)
  ]
  where
    check valid make x = if valid x then Just (make x) else Nothing
    date = either (const Nothing) Just . parseDate
    html = check validHTML
    classes valid make = check (all valid . T.words) (make . T.unwords . T.words)
    flag make x = case T.toLower x of
      "true" -> Just (make True)
      "false" -> Just (make False)
      _ -> Nothing
    importance = fmap Importance . parseImportance

keys :: [T.Text]
keys = map fst parsers

entry :: T.Text -> T.Text -> Either T.Text Entry
entry k v = do
  parser <- maybe (Left $ "Unknown GTX key: " <> k) Right (lookup k parsers)
  let label = if k == "id" then "ID (id)" else k
      invalid = Left ("Invalid GTX " <> label <> ": " <> tshow v)
  when (T.null (T.strip v) || T.any isControl v) invalid
  maybe invalid Right (parser v)

fromPairs :: [Pair] -> Either T.Text Misc
fromPairs raw = do
  entries <- traverse (uncurry entry) raw
  unique <- dedup [] entries
  let names = map (fst . pair) unique
  when (any (`elem` names) ["thumbnail-text","thumbnail-css"] && "thumbnail" `notElem` names) $
    Left "GTX thumbnail-text and thumbnail-css require a thumbnail"
  pure (Misc unique)
  where
    -- A field has very few entries. Preserve the first position of each key.
    dedup _ [] = Right []
    dedup seen (x:xs) = case lookup k seen of
      Nothing -> (x:) <$> dedup ((k,x):seen) xs
      Just previous | x == previous -> dedup seen xs
                    | otherwise -> Left ("Conflicting GTX values for " <> k)
      where k = fst (pair x)

parseMisc :: T.Text -> Either T.Text Misc
parseMisc raw = parseRaw raw >>= fromPairs

parseRaw :: T.Text -> Either T.Text [Pair]
parseRaw raw
  | T.null s || s == "[]" = Right []
  | "[" `T.isPrefixOf` s = case P.parseAll (P.list (P.pair P.string P.string)) s of
      Just xs -> Right xs
      Nothing -> either (Left . T.pack) Right (readEither (T.unpack s)) -- OK: Read fallback for historical Show syntax
  | otherwise = parseNakedKV s
  where s = T.strip raw

-- Legacy input only. Account for every token, in either order.
parseNakedKV :: T.Text -> Either T.Text [Pair]
parseNakedKV field = do
  let (dois, ids) = partition (T.any (== '/')) (T.words field)
  unless (length dois <= 1 && length ids <= 1) $ Left ("Ambiguous naked DOI/ID field: " <> field)
  pure $ map ((,) "doi") dois ++ map ((,) "id") ids
