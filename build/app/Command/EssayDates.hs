{-# LANGUAGE OverloadedStrings #-}
-- Read-only comparison for #52. Never scrape a live page or select one
-- of several GTX rows silently. The caller supplies same-build HTML.
module Command.EssayDates (main) where

import Control.Monad (forM_, unless, when)
import qualified Data.ByteString.Lazy.Char8 as BL (putStrLn)
import qualified Data.Map.Strict as M (findWithDefault, fromListWith, lookup, toAscList)
import qualified Data.Text as T (null, pack, strip, unpack, Text)
import qualified Data.Text.IO as TIO (readFile)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.FilePath (isRelative, normalise, splitDirectories, takeExtension, (</>))

import Data.Aeson (encode, object, Value, (.=))
import qualified Data.Aeson.Key as Key (fromString)
import qualified Data.Aeson.KeyMap as KM (member)
import Text.HTML.TagSoup (parseTags, Tag(TagClose, TagOpen))

import qualified Hakyll.Core.Metadata as H (lookupString, Metadata)
import Hakyll.Core.Provider.Metadata (parsePage)

import Annotation.Gwernnet (dateField, DateField(..))
import qualified Annotation.Gwernnet as Essay (dropToBody, parseEssayMetadata, scopedAbstract, scopeOf, Abstract(Absent, OptOut),
                                               EssayMetadata(essayIssued, essayModified), Scope(NamedSection, WholePage))
import Boundary (fileT)
import EssaySource (anchorIndex, parseBody, Anchor(..))
import GTXRecords (item, key, location, readDirectory, records, review, usageError)
import LinkMetadataTypes (markdownRoute)
import Metadata.Calendar (renderDate)
import URLParts (hasFragment, splitFragment)

data Dates = Dates DateField DateField

sourceField :: H.Metadata -> String -> DateField
sourceField meta keyName = case H.lookupString keyName meta of
  Just raw -> dateField (T.pack raw) -- OK: Hakyll.lookupString returns String
  Nothing | KM.member (Key.fromString keyName) meta -> Invalid "non-scalar"
          | otherwise -> Missing

describe :: DateField -> Value
describe Missing = object ["missing" .= True]
describe (Invalid t) = object ["invalid" .= t]
describe (Observed d) = object ["value" .= renderDate d]

dates :: Dates -> Value
dates (Dates c m) = object ["created" .= describe c, "modified" .= describe m]

-- Only compare explicit dates. A fallback to the publication date cannot
-- establish when a page changed. A different creation date might be a
-- deliberately curated date for an earlier work hosted on that page.
compareDates :: Dates -> Dates -> T.Text
compareDates (Dates (Observed c) (Observed m)) (Dates (Observed c') (Observed m'))
  | c /= c' = "review-publication"
  | m /= m' = "different-modification"
  | otherwise = "match"
compareDates _ _ = "incomplete"

htmlReport :: FilePath -> T.Text -> Dates -> IO Value
htmlReport path url sourceDates = do
  exists <- doesFileExist path
  if not exists then pure (object ["status" .= ("missing" :: T.Text)]) else do
    tags <- parseTags <$> TIO.readFile path
    let parsed = do
          meta <- Essay.parseEssayMetadata (takeWhile Essay.dropToBody tags)
          (_,body) <- Essay.scopedAbstract (Essay.scopeOf url) tags
          pure (meta,body)
        status reason = object ["status" .= (reason :: T.Text)]
    pure $ case parsed of
      Right (meta,body) | any (not . Essay.dropToBody) tags && TagClose "body" `elem` tags ->
        let actual = Dates (dateField (Essay.essayIssued meta)) (dateField (Essay.essayModified meta))
            anchors = case Essay.scopeOf url of
              Essay.WholePage -> Nothing
              Essay.NamedSection anchor -> case
                  [el | TagOpen el attrs <- takeWhile (/= TagClose "body") (dropWhile Essay.dropToBody tags),
                        lookup "id" attrs == Just anchor] of
                [] -> Just "missing-anchor"
                [el] | el `elem` ["section","h1","h2","h3","h4","h5","h6"] -> Nothing
                     | otherwise -> Just "non-heading"
                _ -> Just "ambiguous-anchor"
        in case body of
          _ | Just problem <- anchors -> status problem
          Essay.OptOut -> status "suppressed"
          _ -> object ["status" .= compareDates sourceDates actual, "dates" .= dates actual,
                       "abstract_present" .= (body /= Essay.Absent)]
      _ -> status "invalid"

main :: IO ()
main = review $ do
  args <- getArgs
  let sections = "--sections" `elem` args
      remaining = filter (/= "--sections") args
      (site,files) = case remaining of
        "--html":dir:rest -> (Just dir,rest)
        _ -> (Nothing,remaining)
      inputs = [ (src,route,"/" <> fileT (route ++ fragment))
               | arg <- files, let (path,fragment) = break (== '#') arg
                                   src = normalise path
                                   route = markdownRoute src ]
      valid (path,_,_) = isRelative path && takeExtension path == ".md"
                          && ".." `notElem` splitDirectories path
  when (null files || not (all valid inputs)) $
    usageError "Usage from wiki root: essay-dates [--sections] [--html _site] PAGE.md[#section] ..."
  stores <- readDirectory "metadata"
  let byURL = M.fromListWith (++) [(fst (key r),[r]) | store <- stores, r <- records store]
      -- Discover only annotated sections. A key with several records
      -- remains ambiguous even if just one of them has an abstract.
      hasBody r = let (_,_,_,_,_,_,body) = item r in not (T.null (T.strip body))
      children = M.fromListWith (++)
        [(base,[u]) | (u,rs) <- M.toAscList byURL, let (base,suffix) = splitFragment u,
                      not (T.null suffix), any hasBody rs]
      scope _ Essay.WholePage = "page"
      scope parsed (Essay.NamedSection keyName) = case parsed of
        Left _ -> "invalid-source"
        Right anchors -> case M.lookup keyName anchors of
          Nothing -> "missing-anchor"
          Just Heading -> "heading"
          Just Container -> "div"
          Just Other -> "non-heading"
          Just Ambiguous -> "ambiguous-anchor" :: T.Text
  forM_ inputs $ \(src,route,requested) -> do
    let urls | sections && not (hasFragment requested) =
                 reverse (M.findWithDefault [] requested children)
             | otherwise = [requested]
    unless (null urls) $ do
      raw <- TIO.readFile src
      let page = parsePage (T.unpack raw) -- OK: Hakyll.parsePage takes String
          anchors = case page of
            Left _ -> Left "invalid source"
            Right (_,body) -> anchorIndex <$> parseBody (T.pack body) -- OK: Hakyll body
      forM_ urls $ \url -> do
        let emit fields = BL.putStrLn $ encode $ object (["source" .= src, "url" .= url,
                    "scope" .= scope anchors (Essay.scopeOf url)] ++ fields)
        case page of
          Left _ -> emit ["status" .= ("invalid-source" :: T.Text)]
          Right (meta,_) -> do
            let original = Dates (sourceField meta "created") (sourceField meta "modified")
                matches = M.findWithDefault [] url byURL
                status t = ["status" .= (t :: T.Text)]
                summary = case matches of
                  [] -> status "missing-record"
                  [r] -> let (_,_,issued,modified,_,_,body) = item r
                             stored = Dates (dateField issued) (dateField modified)
                         in status (compareDates original stored) ++
                            ["gtx" .= dates stored, "has_abstract" .= not (T.null (T.strip body))]
                  _ -> status "multiple-records"
            rendered <- case site of
              Nothing -> pure []
              Just dir -> do
                report <- htmlReport (dir </> route) url original
                pure ["html" .= report]
            emit (["markdown" .= dates original, "locations" .= map location matches] ++ summary ++ rendered)
