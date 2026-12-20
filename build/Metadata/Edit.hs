{-# LANGUAGE OverloadedStrings #-}
-- Exact, batched edits of the GTX miscellaneous key-value field. This module is
-- deliberately independent of the scraper and GTX's normalizing writer: changing
-- inversion must not rewrite authors, dates, tags, abstracts, or other records.
module Metadata.Edit
  ( Edit(..), CheckedEdit, asEdit, Document, parseDocument, renderDocument, planEdits, planEditsBytes
  , canonicalizeURL, parseBatch, validateEdit, localInvertFiles, setKV, parseKV, parseNakedKV
  ) where

import Control.Monad (foldM, unless, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Char (chr, digitToInt, isControl, isHexDigit, isSpace, toLower)
import Data.Containers.ListUtils (nubOrd)
import Data.List (intersperse, partition)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import qualified Data.Set as S
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath ((</>), isAbsolute, splitDirectories, takeExtension)
import Metadata.ID (isValidID)
import Metadata.URLKey (invalidGTXKey)
import Metadata.URLCruft (canonicalURL)
import Text.Read (readEither)

data Edit = Edit { editURL :: T.Text, editKey :: T.Text, editValue :: Maybe T.Text }
  deriving (Eq, Show)

-- Only validateEdit can construct these. A generic assignment cannot set a
-- reserved key, and deleting a malformed value never requires validating it.
data CheckedEdit = CheckedEdit T.Text Assignment deriving (Eq, Show)
data Assignment = Delete T.Text | SetInvert Bool | SetID T.Text | SetOther T.Text T.Text
  deriving (Eq, Show)

asEdit :: CheckedEdit -> Edit
asEdit (CheckedEdit u op) = case op of
  Delete k -> Edit u k Nothing
  SetInvert b -> Edit u "invert" (Just (tshow b))
  SetID v -> Edit u "id" (Just v)
  SetOther k v -> Edit u k (Just v)

-- In a one-shot edit, keep each run of unrelated records as a single
-- slice, including the separators within it. Only targets need URL keys.
data Record = Record T.Text [T.Text] | Unchanged B.ByteString
  deriving (Eq, Show)

data Document = Document { documentNewline :: B.ByteString, documentRecords :: [Record] }
  deriving (Eq, Show)

-- (Local, not `Utils.tshow`: this module & the `changeMetadata` tool built on it stay free of `Utils` & its package dependencies.)
tshow :: Show a => a -> T.Text
tshow = T.pack . show -- OK: `show` produces a `String`

parseDocument :: T.Text -> Either T.Text Document
parseDocument = parseFor (const True) . TE.encodeUtf8

-- A filtered document is only valid for these edits. Keep it private and
-- return a lazy replacement for each changed file, in input order.
planEditsBytes :: T.Text -> [CheckedEdit] -> [B.ByteString] -> Either T.Text [Maybe B.ByteString]
planEditsBytes today edits inputs = do
  let targets = S.fromList $ map (TE.encodeUtf8 . editURL . asEdit) edits
      wanted = case S.toList targets of
        [url] -> (== url)
        _ -> (`S.member` targets)
  docs <- mapM (parseFor wanted) inputs
  changed <- planChecked today edits docs
  pure [if old == new then Nothing else Just (renderDocumentBytes new) | (old,new) <- zip docs changed]

-- Validate all files, even if an earlier file owns the target. A record
-- consists of its URL, five more mandatory fields and at least a tag line.
parseFor :: (B.ByteString -> Bool) -> B.ByteString -> Either T.Text Document
parseFor wanted raw
  | B.null raw = Right $ Document "\n" []
  | not (B.isValidUtf8 raw) = Left "Invalid UTF-8 in GTX file"
  | not (header `B.isPrefixOf` raw) = Left "GTX must begin with --- followed by a newline"
  | otherwise = Document nl <$> scan body body
  where
    nl = if "---\r\n" `B.isPrefixOf` raw then "\r\n" else "\n"
    header = "---" <> nl
    body = B.drop (B.length header) raw
    -- 'pending' starts at the first unreported record. 'current' starts
    -- at the record being checked. Both are suffixes of the input.
    scan pending current = do
      let (record,rest) = splitRecord nl header current
          fields = if nl == "\n" then C.count '\n' record else T.count "\r\n" (TE.decodeUtf8 record)
      unless (fields >= 6) $ Left "GTX record is missing mandatory fields"
      let key = fst $ B.breakSubstring nl record
          url = TE.decodeUtf8 key
          -- Printable ASCII needs no Unicode whitespace check.
          suspicious = C.any (\c -> c <= ' ' || c > '~') key
      when (B.null key || (suspicious && T.any isSpace url)) $ Left $ "Invalid GTX URL: " <> tshow url
      if wanted key
        then do
          more <- maybe (Right []) (\next -> scan next next) rest
          let prefix = B.length pending - B.length current - B.length nl - B.length header
              fieldsText = T.splitOn (TE.decodeUtf8 nl) (TE.decodeUtf8 record)
              records = Record url fieldsText : more
          pure $ if prefix > 0 then Unchanged (B.take prefix pending) : records else records
        else case rest of
          Nothing -> Right [Unchanged pending]
          Just next -> scan pending next

-- Look only at line boundaries. Both sides of a separator must match the
-- file's newline. Distinguish EOF from a separator with no record after it.
splitRecord :: B.ByteString -> B.ByteString -> B.ByteString -> (B.ByteString, Maybe B.ByteString)
splitRecord nl header body = search body
  where
    search remaining = case C.elemIndex '\n' remaining of
      Nothing -> (body, Nothing)
      Just n ->
        let rest = B.drop (n+1) remaining
            end = B.length body - B.length rest - B.length nl
        in if header `B.isPrefixOf` rest && nl `B.isPrefixOf` B.drop end body
           then (B.take end body, Just (B.drop (B.length header) rest))
           else search rest

renderDocument :: Document -> T.Text
renderDocument = TE.decodeUtf8 . renderDocumentBytes

renderDocumentBytes :: Document -> B.ByteString
renderDocumentBytes (Document _ []) = ""
renderDocumentBytes (Document nl rs) = B.concat $ header : intersperse (nl <> header) (map bytes rs)
  where
    header = "---" <> nl
    bytes (Record _ ls) = TE.encodeUtf8 $ T.intercalate (TE.decodeUtf8 nl) ls
    bytes (Unchanged body) = body

-- Match the GTX dictionary forms without normalizing any other field. Refuse
-- ambiguous naked values instead of guessing which metadata should be discarded.
parseKV :: T.Text -> Either T.Text [(T.Text, T.Text)]
parseKV raw
  | T.null s || s == "[]" = Right []
  | "[" `T.isPrefixOf` s = do
      kvs <- either (Left . T.pack) Right (readEither (T.unpack s)) -- OK: `Read` parses a `String` & reports in one
      unless (all (\(k,v) -> not (T.null k || T.null v)) kvs) $ Left "Empty GTX key/value"
      pure kvs
  | otherwise = parseNakedKV s
  where s = T.strip raw

-- A shorthand line accounts for every token: at most one slash-bearing DOI
-- and one candidate ID. The GTX reader also validates the site's ID grammar.
parseNakedKV :: T.Text -> Either T.Text [(T.Text, T.Text)]
parseNakedKV field =
  let (dois, ids) = partition (T.any (== '/')) $ T.words field
  in if length dois <= 1 && length ids <= 1
     then Right $ map ((,) "doi") dois ++ map ((,) "id") ids
     else Left $ "Ambiguous naked DOI/ID field: " <> field

-- Keep the first occurrence's position and remove only further copies of the
-- edited key. Unrelated entries, including questionable duplicates, survive.
setKV :: T.Text -> Maybe T.Text -> [(T.Text, T.Text)] -> [(T.Text, T.Text)]
setKV key value = go
  where
    go [] = maybe [] (\v -> [(key,v)]) value
    go ((k,v):rest)
      | k == key = maybe [] (\v' -> [(key,v')]) value ++ filter ((/= key) . fst) rest
      | otherwise = (k,v) : go rest

validateEdit :: Edit -> Either T.Text CheckedEdit
validateEdit (Edit url key value) = do
  when (T.null url || T.any isSpace url) $ Left $ "Invalid URL: " <> tshow url
  -- the rule of the normalizing GTX writer & of the metadata check: a key stored here must be readable there
  when (invalidGTXKey url) $ Left $ "Invalid URL (reserved, or containing a control character, '\"', '<', '>' or encoded markup): " <> tshow url
  unless ("/" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url || "http://" `T.isPrefixOf` url) $
    Left $ "Expected a site path or HTTP(S) URL: " <> url
  when (T.null key || T.any (\c -> isSpace c || isControl c || c == '=') key) $
    Left $ "Invalid metadata key: " <> tshow key
  CheckedEdit url <$> case value of
    Nothing -> Right (Delete key)
    Just "" -> Left "Empty metadata values are invalid; use --delete KEY instead"
    Just v | key == "invert" -> case T.map toLower v of
      "true" -> Right (SetInvert True)
      "false" -> Right (SetInvert False)
      _ -> Left "invert must be true or false (case-insensitive)"
    Just v | key == "id" -> if isValidID v then Right (SetID v) else Left $ "Invalid GTX ID: " <> tshow v
    Just v -> Right (SetOther key v)

canonicalizeURL :: FilePath -> T.Text -> Either T.Text T.Text
canonicalizeURL root input = do
  let local = case T.stripPrefix (T.pack root <> "/") input of -- OK: the wiki root is a `FilePath`
        Just p -> T.cons '/' p
        Nothing -> input
      host = foldl (\p prefix -> maybe p (T.cons '/') (T.stripPrefix prefix p)) local
                   ["https://gwern.net/", "http://gwern.net/", "//gwern.net/"]
      relative = case T.stripPrefix "./" host of
        Just p -> T.cons '/' p
        Nothing | "doc/" `T.isPrefixOf` host || "static/" `T.isPrefixOf` host -> T.cons '/' host
                | otherwise -> host
      path = T.takeWhile (\c -> c /= '?' && c /= '#') relative
      image = map toLower (takeExtension (T.unpack path)) `elem` -- OK: `System.FilePath`'s notion of an extension
                [".jpg", ".jpeg", ".png", ".gif", ".svg", ".webp", ".avif", ".bmp", ".ico", ".tif", ".tiff" :: String]
      -- A network-path reference starts with // but is still external: its
      -- query can identify a different image, just as in an HTTPS URL.
      canonical | image && "/" `T.isPrefixOf` relative && not ("//" `T.isPrefixOf` relative) = path
                | image = T.takeWhile (/= '#') relative
                | otherwise = canonicalURL relative -- a pasted 'Foo_%28bar%29' edits the 'Foo_(bar)' record, & '…?utm_source=x' the '…' record
  _ <- validateEdit (Edit canonical "_validation" (Just "value"))
  pure canonical

-- GTX keys may already contain literal percent signs or hashes. Check the exact
-- filename first, then a URL-decoded alternative, without changing the key/case.
-- Only safe paths inside root are candidates; deletion needs no existing file.
localInvertFiles :: FilePath -> Edit -> Either T.Text [FilePath]
localInvertFiles root (Edit url "invert" (Just _))
  | "/" `T.isPrefixOf` url && not ("//" `T.isPrefixOf` url) = do
      let literal = T.unpack (T.drop 1 url) -- OK: from here on it is a file path
          safe candidate = not (null candidate || isAbsolute candidate || ".." `elem` splitDirectories candidate || any isControl candidate)
          path = T.takeWhile (`notElem` ("?#" :: String)) (T.drop 1 url)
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

-- The four inputs are me, full, half, auto, in lookup precedence order. Resolve
-- ownership before applying edits, then append promoted and new entries once.
-- Duplicate *targeted* URL records in the winning file are errors. Other records
-- are never deduplicated by converting an entire GTX file into a Map.
planEdits :: T.Text -> [Edit] -> [Document] -> Either T.Text [Document]
planEdits today edits docs = do
  checked <- mapM validateEdit edits
  planChecked today checked docs

planChecked :: T.Text -> [CheckedEdit] -> [Document] -> Either T.Text [Document]
planChecked today edits docs = do
  unless (length docs == 4) $ Left "Expected me/full/half/auto GTX documents"
  editMap <- foldM insertEdit M.empty (map asEdit edits)
  let byURL = M.fromListWith (++) [(u,[(k,v)]) | ((u,k),v) <- M.toList editMap]
      -- With one URL, count matches directly. Only the winning file must
      -- have a unique match. Lower-precedence copies are left alone.
      counts rs
        | M.size byURL == 1 = \url -> length [() | Record u _ <- rs, u == url]
        | otherwise = let index = M.fromListWith (+) [(u,1 :: Int) | Record u _ <- rs, M.member u byURL]
                      in \url -> M.findWithDefault 0 url index
      lookups = map (counts . documentRecords) docs
  destinations <- mapM (destination lookups) $ M.toList byURL
  let changes = M.fromList [(u,(i,kvs)) | (u,i,kvs) <- destinations]
  modified <- mapM (modifyDoc changes) $ zip [(0 :: Int)..] docs
  let half = modified !! 2
      auto = modified !! 3
      promote (Record u _) = maybe False ((== 3) . fst) (M.lookup u changes)
      promote (Unchanged _) = False
      (promoted,kept) = partition promote (documentRecords auto)
      new = [newRecord today u kvs | (u,i,kvs) <- destinations, i == 4, any (isJust . snd) kvs]
      half' = half { documentRecords = documentRecords half ++ promoted ++ new }
  pure [head modified, modified !! 1, half', auto { documentRecords = kept }]
  where
    insertEdit m (Edit u k v) = case M.lookup (u,k) m of
      Just old | old /= v -> Left $ "Conflicting batch values for " <> u <> " / " <> k
      _ -> Right $ M.insert (u,k) v m
    destination lookups (u,kvs) = do
      let found = [(i,n) | (i,count) <- zip [(0 :: Int)..] lookups, let n = count u, n > 0]
      case found of
        [] -> pure (u,4,kvs)
        ((i,n):_) -> do
          unless (n == 1) $ Left $ "Duplicate targeted URL in " <> ["me","full","half","auto"] !! i <> ".gtx: " <> u
          pure (u,i,kvs)
    modifyDoc changes (i,doc) = do
      rs <- mapM (modifyRecord changes i) $ documentRecords doc
      pure $ doc { documentRecords = rs }
    modifyRecord changes i r@(Record u ls) | Just (source,kvs) <- M.lookup u changes, i == source = do
      old <- parseKV (ls !! 5)
      let new = foldl (\xs (k,v) -> setKV k v xs) old kvs
          field = if null new then "" else tshow new
      pure $ if new == old then r else Record u (take 5 ls ++ [field] ++ drop 6 ls)
    modifyRecord _ _ r = Right r
    newRecord date u kvs = Record u
      [u,"","","",date,tshow [(k,v) | (k,Just v) <- kvs],"",""]
