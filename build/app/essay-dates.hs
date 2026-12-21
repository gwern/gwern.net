{-# LANGUAGE OverloadedStrings #-}
-- Read-only comparison for #52. Never scrape a live page or select one
-- of several GTX rows silently. The caller supplies same-build HTML.
module Main (main) where

import Control.Monad (forM_, when)
import Data.Aeson (Value, encode, object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy.Char8 as BL
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Hakyll.Core.Metadata as H
import Hakyll.Core.Provider.Metadata (parsePage)
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.FilePath ((</>), isRelative, normalise, splitDirectories, takeExtension)
import Text.HTML.TagSoup (Tag(..), parseTags)

import qualified Annotation.Gwernnet as Essay
import Boundary (fileT)
import GTXRecords (item, key, records, location, readDirectory, review, usageError)
import LinkMetadataTypes (markdownRoute)
import Metadata.Calendar (PartialDate, parseDate, renderDate)

data Field = Missing | Invalid T.Text | Known PartialDate deriving (Eq)
data Dates = Dates Field Field

field :: T.Text -> Field
field t
  | t `elem` ["","N/A","2009-01-01"] = Missing
  | otherwise = either (const (Invalid t)) Known (parseDate t)

sourceField :: H.Metadata -> String -> Field
sourceField meta keyName = case H.lookupString keyName meta of
  Just raw -> field (T.pack raw) -- OK: Hakyll.lookupString returns String
  Nothing | KM.member (Key.fromString keyName) meta -> Invalid "non-scalar"
          | otherwise -> Missing

describe :: Field -> Value
describe Missing = object ["missing" .= True]
describe (Invalid t) = object ["invalid" .= t]
describe (Known d) = object ["value" .= renderDate d]

dates :: Dates -> Value
dates (Dates c m) = object ["created" .= describe c, "modified" .= describe m]

-- Only compare explicit dates. A fallback to the publication date cannot
-- establish when a page changed. A different creation date might be a
-- deliberately curated date for an earlier work hosted on that page.
compareDates :: Dates -> Dates -> T.Text
compareDates (Dates (Known c) (Known m)) (Dates (Known c') (Known m'))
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
        let actual = Dates (field (Essay.essayIssued meta)) (field (Essay.essayModified meta))
        in case body of
          Essay.OptOut -> status "suppressed"
          _ -> object ["status" .= compareDates sourceDates actual, "dates" .= dates actual,
                       "abstract_present" .= (body /= Essay.Absent)]
      _ -> status "invalid"

main :: IO ()
main = review $ do
  args <- getArgs
  let (site,files) = case args of
        "--html":dir:rest -> (Just dir,rest)
        _ -> (Nothing,args)
      inputs = [ (src,route,"/" <> fileT (route ++ fragment))
               | arg <- files, let (path,fragment) = break (== '#') arg
                                   src = normalise path
                                   route = markdownRoute src ]
      valid (path,_,_) = isRelative path && takeExtension path == ".md"
                          && ".." `notElem` splitDirectories path
  when (null files || not (all valid inputs)) $
    usageError "Usage from wiki root: essay-dates [--html _site] PAGE.md[#section] ..."
  stores <- readDirectory "metadata"
  let byURL = M.fromListWith (++) [(fst (key r),[r]) | store <- stores, r <- records store]
  forM_ inputs $ \(src,route,url) -> do
    raw <- TIO.readFile src
    let emit fields = BL.putStrLn $ encode $ object (["source" .= src, "url" .= url] ++ fields)
    case parsePage (T.unpack raw) of -- OK: Hakyll.parsePage takes String
      Left _ -> emit ["status" .= ("invalid-source" :: T.Text)]
      Right (meta,_) -> do
        let original = Dates (sourceField meta "created") (sourceField meta "modified")
            matches = M.findWithDefault [] url byURL
            status t = ["status" .= (t :: T.Text)]
            summary = case matches of
              [] -> status "missing-record"
              [r] -> let (_,_,issued,modified,_,_,body) = item r
                         stored = Dates (field issued) (field modified)
                     in status (compareDates original stored) ++
                        ["gtx" .= dates stored, "has_abstract" .= not (T.null (T.strip body))]
              _ -> status "multiple-records"
        rendered <- case site of
          Nothing -> pure []
          Just dir -> do
            report <- htmlReport (dir </> route) url original
            pure ["html" .= report]
        emit (["markdown" .= dates original, "locations" .= map location matches] ++ summary ++ rendered)
