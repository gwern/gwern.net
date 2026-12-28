{-# LANGUAGE OverloadedStrings #-}
-- Exact, batched edits of the GTX miscellaneous key-value field. This module is
-- deliberately independent of the scraper and GTX's normalizing writer: changing
-- inversion must not rewrite authors, dates, tags, abstracts, or other records.
module Metadata.Edit (asEdit, canonicalizeURL, localInvertFiles, parseBatch, parseDocument, parseKV, planEdits, planEditsBytes, renderDocument, setKV,
                      validateEdit, Document, Edit(Edit)) where

import Control.Monad (foldM, unless, when)
import qualified Data.ByteString as B (breakSubstring, concat, length, null, pack, take, unpack, ByteString)
import qualified Data.ByteString.Char8 as C (any)
import Data.Char (chr, digitToInt, isControl, isHexDigit, isSpace, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (intersperse)
import qualified Data.Map.Strict as M (elems, empty, fromListWith, insert, lookup, member, toList, traverseWithKey)
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as S (fromList, member, toList)
import qualified Data.Text as T (any, cons, drop, dropWhileEnd, intercalate, isPrefixOf, lines, null, pack, splitOn, strip, stripPrefix, unpack, Text)
import qualified Data.Text.Encoding as TE (decodeUtf8, decodeUtf8', encodeUtf8)
import System.FilePath (isAbsolute, splitDirectories, takeExtension, (</>))

import Boundary (tshow) -- (not `Utils`: this module & the `changeMetadata` tool built on it stay free of it & its package dependencies)
import Metadata.Arxiv (checkArxivDOI)
import Metadata.GTXFormat (newline, nextRecord, startDocument, LineEnding, Slice(Slice))
import qualified Metadata.Misc as Misc (doiValue, entry, fromPairs, pair, pairs, parseMisc, parseRaw, render, Entry)
import Metadata.Stores (at, enumerate, filename, Owner(Auto), Stores(auto, half, Stores))
import Metadata.URLCruft (canonicalURL, deduplicateURL)
import Metadata.URLKey (invalidGTXKey)
import URLParts (dropFragment, dropSuffix)

import Config.FileExtension (imageURLExtensions)

data Edit = Edit { editURL :: T.Text, editKey :: T.Text, editValue :: Maybe T.Text }
  deriving (Eq, Show)

-- Only validateEdit can construct these. Deleting a malformed value never
-- requires validating it. Assignments share the writer's checked vocabulary.
data CheckedEdit = CheckedEdit T.Text Assignment deriving (Eq, Show)
data Assignment = Delete T.Text | Set Misc.Entry deriving (Eq, Show)

asEdit :: CheckedEdit -> Edit
asEdit (CheckedEdit u op) = case op of
  Delete k -> Edit u k Nothing
  Set e -> let (k,v) = Misc.pair e in Edit u k (Just v)

-- In a one-shot edit, keep each run of unrelated records as a single
-- slice, including the separators within it. Only targets need URL keys.
data Record = Record T.Text [T.Text] | Unchanged B.ByteString
  deriving (Eq, Show)

data Document = Document { documentNewline :: LineEnding, documentRecords :: [Record] }
  deriving (Eq, Show)

parseDocument :: T.Text -> Either T.Text Document
parseDocument = parseFor (const True) . TE.encodeUtf8

-- A filtered document is only valid for these edits. Keep it private and
-- return a lazy replacement for each changed file, in input order.
planEditsBytes :: T.Text -> [CheckedEdit] -> Stores B.ByteString -> Either T.Text (Stores (Maybe B.ByteString))
planEditsBytes today edits inputs = do
  let targets = S.fromList $ map (TE.encodeUtf8 . editURL . asEdit) edits
      wanted = case S.toList targets of
        [url] -> (== url)
        _ -> (`S.member` targets)
  docs <- mapM (parseFor wanted) inputs
  changed <- planChecked today edits docs
  pure $ fmap (\(owner,new) -> if at owner docs == new then Nothing else Just (renderDocumentBytes new))
              (enumerate changed)

-- Validate all files, even if an earlier file owns the target. A record
-- consists of its URL, five more mandatory fields and at least a tag line.
parseFor :: (B.ByteString -> Bool) -> B.ByteString -> Either T.Text Document
parseFor wanted raw = do
    (ending, body) <- startDocument raw
    Document ending <$> maybe (Right []) (\bytes -> scan ending 1 bytes bytes) body
  where
    -- 'pending' starts at the first unreported record.
    scan ending n pending current = do
      Slice record blankTag rest <- nextRecord ending n current
      let nl = newline ending
          header = "---" <> nl
      let key = fst $ B.breakSubstring nl record
          url = TE.decodeUtf8 key
          -- Printable ASCII needs no Unicode whitespace check.
          suspicious = C.any (\c -> c <= ' ' || c > '~') key
      when (B.null key || (suspicious && T.any isSpace url)) $ Left $ "Invalid GTX URL: " <> tshow url
      -- Keep a blank final tag separate even on an untargeted row. If
      -- promotion removes its successor it will need a terminator at EOF.
      if wanted key || blankTag
        then do
          more <- maybe (Right []) (\next -> scan ending (n+1) next next) rest
          let prefix = B.length pending - B.length current - B.length nl - B.length header
              fieldsText = T.splitOn (TE.decodeUtf8 nl) (TE.decodeUtf8 record)
              records = Record url fieldsText : more
          pure $ if prefix > 0 then Unchanged (B.take prefix pending) : records else records
        else case rest of
          Nothing -> Right [Unchanged pending]
          Just next -> scan ending (n+1) pending next

renderDocument :: Document -> T.Text
renderDocument = TE.decodeUtf8 . renderDocumentBytes

renderDocumentBytes :: Document -> B.ByteString
renderDocumentBytes (Document _ []) = ""
renderDocumentBytes (Document ending rs) = B.concat $ header : intersperse (nl <> header) (render rs)
  where
    nl = newline ending
    header = "---" <> nl
    render [] = []
    render [r@(Record _ [_,_,_,_,_,_,""])] = [bytes r <> nl]
    render (r:rest) = bytes r : render rest
    bytes (Record _ ls) = TE.encodeUtf8 $ T.intercalate (TE.decodeUtf8 nl) ls
    bytes (Unchanged body) = body

parseKV :: T.Text -> Either T.Text [(T.Text, T.Text)]
parseKV = fmap Misc.pairs . Misc.parseMisc

-- Keep the first occurrence's position and remove only further copies of the
-- edited key. Unrelated entries, including questionable duplicates, survive.
setKV :: T.Text -> Maybe T.Text -> [(T.Text, T.Text)] -> [(T.Text, T.Text)]
setKV key value = go
  where
    go [] = maybe [] (\v -> [(key,v)]) value
    go ((k,v):rest)
      | k == key = maybe [] (\v' -> [(key,v')]) value ++ filter ((/= key) . fst) rest
      | otherwise = (k,v) : go rest

validateURL :: T.Text -> Either T.Text ()
validateURL url = do
  when (T.null url || T.any isSpace url) $ Left $ "Invalid URL: " <> tshow url
  -- the rule of the normalizing GTX writer & of the metadata check: a key stored here must be readable there
  when (invalidGTXKey url) $ Left $ "Invalid URL (reserved, or containing a control character, '\"', '<', '>', encoded markup, or a percent-escape which is not UTF-8): " <> tshow url
  unless ("/" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url || "http://" `T.isPrefixOf` url) $
    Left $ "Expected a site path or HTTP(S) URL: " <> url

validateEdit :: Edit -> Either T.Text CheckedEdit
validateEdit (Edit url key value) = do
  validateURL url
  when (T.null key || T.any (\c -> isSpace c || isControl c || c == '=') key) $
    Left $ "Invalid metadata key: " <> tshow key
  CheckedEdit url <$> case value of
    Nothing -> Right (Delete key)
    Just "" -> Left "Empty metadata values are invalid; use --delete KEY instead"
    Just v -> Set <$> Misc.entry key v

canonicalizeURL :: FilePath -> T.Text -> Either T.Text T.Text
canonicalizeURL root raw = do
  let input = deduplicateURL raw
      local = case T.stripPrefix (T.pack root <> "/") input of -- OK: the wiki root is a `FilePath`
        Just p -> T.cons '/' p
        Nothing -> input
      host = foldl (\p prefix -> maybe p (T.cons '/') (T.stripPrefix prefix p)) local
                   ["https://gwern.net/", "http://gwern.net/", "//gwern.net/"]
      relative = case T.stripPrefix "./" host of
        Just p -> T.cons '/' p
        Nothing | "doc/" `T.isPrefixOf` host || "static/" `T.isPrefixOf` host -> T.cons '/' host
                | otherwise -> host
      path = dropSuffix relative
      image = map toLower (takeExtension (T.unpack path)) `elem` -- OK: `System.FilePath`'s notion of an extension
                (imageURLExtensions :: [String])
      -- A network-path reference ('//host/…') is not a site path: `validateURL` below rejects it
      -- (#26). An external image keeps its query, which can identify a different image.
      canonical | image && "/" `T.isPrefixOf` relative && not ("//" `T.isPrefixOf` relative) = path
                | image = dropFragment relative
                | otherwise = canonicalURL relative -- a pasted 'Foo_%28bar%29' edits the 'Foo_(bar)' record, & '…?utm_source=x' the '…' record
  validateURL canonical
  pure canonical

-- GTX keys may already contain literal percent signs or hashes. Check the exact
-- filename first, then a URL-decoded alternative, without changing the key/case.
-- Only safe paths inside root are candidates; deletion needs no existing file.
localInvertFiles :: FilePath -> Edit -> Either T.Text [FilePath]
localInvertFiles root (Edit url "invert" (Just _))
  | "/" `T.isPrefixOf` url && not ("//" `T.isPrefixOf` url) = do
      let literal = T.unpack (T.drop 1 url) -- OK: from here on it is a file path
          safe candidate = not (null candidate || isAbsolute candidate || ".." `elem` splitDirectories candidate || any isControl candidate)
          path = dropSuffix (T.drop 1 url)
          bytes = B.unpack $ TE.encodeUtf8 path
          decode [] = Right []
          decode (37:a:b:rest)
            | all (isHexDigit . chr . fromIntegral) [a,b] =
                let digit = digitToInt . chr . fromIntegral
                in (fromIntegral (16 * digit a + digit b) :) <$> decode rest
          decode (37:_) = Left ()
          decode (c:rest) = (c :) <$> decode rest
          decoded = do
            decodedBytes <- decode bytes
            either (const $ Left ()) (Right . T.unpack) $ TE.decodeUtf8' $ B.pack decodedBytes -- OK: a file path
          alternatives = either (const []) (\p -> [p | safe p]) decoded
      unless (safe literal) $ Left $ "Invalid local image path: " <> url
      pure $ map (root </>) $ nubOrd $ literal : alternatives
localInvertFiles _ _ = Right []

parseBatch :: FilePath -> T.Text -> Either T.Text [CheckedEdit]
parseBatch root raw = mapM parseLine $ filter significant $ zip [(1 :: Int)..] $ T.lines raw
  where
    significant (_,line) = not (T.null (T.strip line) || "#" `T.isPrefixOf` line)
    parseLine (n,line) = case T.splitOn "\t" (T.dropWhileEnd (== '\r') line) of
      [url,key,value] -> do
        canonical <- canonicalizeURL root url
        validateEdit $ Edit canonical key (Just value)
      _ -> Left $ "Batch line " <> tshow n <> ": expected URL<TAB>KEY<TAB>VALUE"

-- Adapter for callers with complete documents in precedence order.
planEdits :: T.Text -> [Edit] -> [Document] -> Either T.Text [Document]
planEdits today edits [a,b,c,d] = do
  checked <- mapM validateEdit edits
  toList <$> planChecked today checked (Stores a b c d)
planEdits _ _ _ = Left "Expected me/full/half/auto GTX documents"

data EditPlan = NoChange | Rewrite Owner Record | PromoteAuto Record | CreateHalf Record

-- Resolve only targeted records. An ambiguous winner is an error, but
-- duplicates in lower-precedence files must be left untouched.
planChecked :: T.Text -> [CheckedEdit] -> Stores Document -> Either T.Text (Stores Document)
planChecked today edits docs = do
  editMap <- foldM insertEdit M.empty (map asEdit edits)
  let byURL = M.fromListWith (++) [(u,[(k,v)]) | ((u,k),v) <- M.toList editMap]
      matches doc = M.fromListWith (++) [(u,[ls]) | Record u ls <- documentRecords doc, M.member u byURL]
      indexes = enumerate (fmap matches docs)
      winners u = [(owner,rs) | (owner,index) <- toList indexes, Just rs <- [M.lookup u index]]
  plans <- M.traverseWithKey (\u -> plan u (winners u)) byURL
  let apply owner r@(Record u _) = case M.lookup u plans of
        Just (Rewrite source new) | source == owner -> Just new
        Just (PromoteAuto _) | owner == Auto -> Nothing
        _ -> Just r
      apply _ r = Just r
      modify (owner,doc) = doc { documentRecords = mapMaybe (apply owner) (documentRecords doc) }
      changed = fmap modify (enumerate docs)
      promoted = [r | Record u _ <- documentRecords (auto docs), Just (PromoteAuto r) <- [M.lookup u plans]]
      created = [r | CreateHalf r <- M.elems plans]
      dest = half changed
  pure changed { half = dest { documentRecords = documentRecords dest ++ promoted ++ created } }
  where
    insertEdit m (Edit u k v) = case M.lookup (u,k) m of
      Just old | old /= v -> Left $ "Conflicting batch values for " <> u <> " / " <> k
      _ -> Right $ M.insert (u,k) v m
    checkedField u kvs = do
      misc <- either (Left . ((u <> ": ") <>)) Right (Misc.fromPairs kvs)
      checkArxivDOI u (Misc.doiValue misc)
      pure (Misc.render misc)
    plan u [] kvs
      | any (isJust . snd) kvs = do
          field <- checkedField u [(k,v) | (k,Just v) <- kvs]
          pure $ CreateHalf $ Record u [u,"","","",today,field,"",""]
      | otherwise = Right NoChange
    plan u ((owner,[ls]):_) kvs = do
      -- Parse the old spelling without validating values. Only the final
      -- state after the entire batch must pass cross-field checks.
      old <- Misc.parseRaw (ls !! 5)
      let new = foldl (\xs (k,v) -> setKV k v xs) old kvs
      if new == old then pure NoChange else do
        field <- checkedField u new
        let record = Record u (take 5 ls ++ [field] ++ drop 6 ls)
        pure $ case owner of
          Auto -> PromoteAuto record
          _ -> Rewrite owner record
    plan u ((owner,_):_) _ = Left $ "Duplicate targeted URL in " <> T.pack (filename owner) <> ": " <> u -- OK: filename returns a FilePath
