{-# LANGUAGE OverloadedStrings #-}
module Main where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Utils (errorT)
import System.Directory (createDirectory, doesFileExist, withCurrentDirectory)
import System.IO.Temp (withSystemTempDirectory)
import GTX (appendLinkMetadata, appendNegative, upgradeNegative, parseGTX, readGTXFast, rewriteLinkMetadata, validateGTXPaths, writeGTX)
import Metadata.Edit (Edit(..), parseDocument, planEdits, renderDocument, validateEdit)

-- Demand the dictionary from an actual record. Forcing only the outer tuple would
-- miss the original unevaluated validation bindings.
readField :: String -> [(String, String)]
readField field = case parseGTX $ T.unlines ["---", "/test-record", "", "", "", "", T.pack field, "tag"] of
  [(_, (_, _, _, _, kvs, _, _))] -> map (\(k,v) -> (T.unpack k, T.unpack v)) kvs
  _ -> error "Expected one GTX record"

main :: IO ()
main = do
  let checkKey key = validateGTXPaths "sample.gtx" $
        parseGTX $ T.unlines ["---", key, "", "", "", "", "", "tag"]
  forM_ ["/a b", "/tab\there", "/space\xA0", "/control\x7f", "/quote\"", "/a<b", "/a>b",
         "/<em>p</em>", "/%3Cem%3Ep%3C/em%3E", "/%3cem%3ep%3c%2fem%3e", "/trailing "] $ \key -> do
    result <- try (checkKey key) :: IO (Either ErrorCall ())
    case result of
      Left e | "sample.gtx" `isInfixOf` displayException e -> pure ()
      _ -> error $ "Expected invalid URL key: " ++ show key
  let validKeys = ["/a%20b#page=15", "/a%22b", "/x_n_y", "/O'Brien", "/%3C3", "/?q=%3C%3D%3E"]
  mapM_ checkKey validKeys

  -- The exact editor (`changeMetadata`) applies the same rule to the key it would store: it serializes records itself,
  -- so a key which only `writeGTX` refused could be written to half.gtx & then fail the next metadata check.
  let emptyDocs = either errorT (replicate 4) (parseDocument "")
  forM_ ["/a b", "/tab\there", "/space\xA0", "/control\x7f", "/quote\"", "/doc/a<b", "/a>b",
         "/<em>p</em>", "/%3Cem%3Ep%3C/em%3E", "/%3cem%3ep%3c%2fem%3e", "/trailing ", "---", "---.md", ""] $ \key -> do
    let edit = Edit key "note" (Just "x")
    case (validateEdit edit, planEdits "2026-12-13" [edit] emptyDocs) of
      (Left _, Left _) -> pure ()
      _ -> error $ "The editor accepted an invalid URL key: " ++ show key
  forM_ validKeys $ \key -> do
    let edit = Edit key "note" (Just "x")
    case planEdits "2026-12-13" [edit] emptyDocs of
      Right docs -> do -- what the editor would write to half.gtx is readable, & valid, for the normalizing reader:
                       let stored = parseGTX (renderDocument (docs !! 2))
                       unless (map fst stored == [key]) $ error $ "The editor's new record does not read back: " ++ show key
                       validateGTXPaths "half.gtx" stored
      Left e -> error $ "The editor refused a valid URL key: " ++ show key ++ ": " ++ show e

  forM_ ["good-test", "_01234567", "école--section"] $ \v ->
    case planEdits "2026-12-13" [Edit "/id" "id" (Just v)] emptyDocs of
      Right docs | [("/id",(_,_,_,_,[("id",actual)],_,_))] <- parseGTX (renderDocument (docs !! 2))
                 , actual == v -> pure ()
      _ -> error $ "GTX ID did not round-trip through the exact editor: " ++ show v
  forM_ ["bad/id", "2024-02-29", "-bad"] $ \v ->
    case planEdits "2026-12-13" [Edit "/id" "id" (Just v)] emptyDocs of
      Left _ -> pure ()
      Right _ -> error $ "Invalid ID accepted: " ++ show v

  -- A record whose key is the separator (an empty first record shifts every field up a line) is reported with its number, not dropped.
  let forced :: T.Text -> IO (Either ErrorCall Int)
      forced = try . evaluate . length . show . parseGTX
  shifted <- forced (T.unlines ["---","---","","","","","","tag"])
  case shifted of
    Left e | "record #1" `isInfixOf` displayException e -> pure ()
    _ -> error $ "Expected the separator key to be rejected with its record number, got: " ++ show shifted
  shiftedLater <- forced (T.unlines ["---","/ok","","","","","","tag","","---","---","","","","","","tag"])
  case shiftedLater of
    Left _ -> pure ()
    _ -> error $ "Expected an empty record in the middle of a file to be rejected, got: " ++ show shiftedLater

  -- A zero-byte file is 0 records; anything else must begin with the separator & hold whole records.
  unless (null (parseGTX "")) $ error "An empty GTX file should be 0 records"
  forM_ ["-", "---", "--- \n/a\n", "/a\n\n\n\n\n\ntag\n", "---\n", "---\n/a\n\n", "---\n/a\n\n\n\n\n\ntag\n\n---\n"] $ \malformed -> do
    result <- forced malformed
    case result of
      Left _ -> pure ()
      Right _ -> error $ "Expected a malformed non-empty GTX file to be rejected: " ++ show malformed

  -- Both readers agree on record boundaries. A final tag may have no
  -- terminating newline, but an empty tag needs an actual line.
  forM_ ["\n","\r\n"] $ \nl -> do
    let prefix key = T.intercalate nl ["---",key,"Title","Author","2021","2022","",""]
        first = prefix "/first"
        next = prefix "/last" <> "tag"
    forM_ [first <> nl, first <> "tag", first <> "tag" <> nl,
           first <> nl <> next, first <> "tag" <> nl <> "Text" <> nl <> next] $ \bytes -> do
      doc <- either errorT pure (parseDocument bytes)
      unless (renderDocument doc == bytes) $ error "GTX newline conversion during round trip"
      let parsed = parseGTX bytes
          expectedKeys = if "/last" `T.isInfixOf` bytes then ["/first","/last"] else ["/first"]
      unless (map fst parsed == expectedKeys && all (\(_, (t,_,_,_,_,_,_)) -> t == "Title") parsed) $
        error "GTX fields changed with newline convention"
    let dbWithBlankTag = first <> nl <> next
    autoDoc <- either errorT pure (parseDocument dbWithBlankTag)
    promoted <- either errorT pure $ planEdits "2026-01-01" [Edit "/last" "note" (Just "x")]
                  (take 3 emptyDocs ++ [autoDoc])
    unless (map fst (parseGTX (renderDocument (last promoted))) == ["/first"]) $
      error "promotion lost the preceding blank tag at EOF"
    forM_ [first, "---" <> nl, next <> nl <> "---" <> nl] $ \bytes -> do
      result <- forced bytes
      case (parseDocument bytes, result) of
        (Left _, Left _) -> pure ()
        _ -> error "readers disagreed on truncated GTX"
    withSystemTempDirectory "gtx-layout" $ \dir -> withCurrentDirectory dir $ do
      createDirectory "metadata"
      let db = "metadata/auto.gtx"
          item = ("Recovered","","2021","2022",[],[],"First\nSecond")
      TIO.writeFile db next
      receipt <- appendNegative "/new"
      upgraded <- upgradeNegative receipt item
      contents <- TIO.readFile db
      stored <- readGTXFast db
      unless (upgraded && (next <> nl <> "---" <> nl) `T.isPrefixOf` contents &&
              not ("\n" `T.isInfixOf` T.replace nl "" contents) && map fst stored == ["/last","/new"]) $
        error "appending or upgrading a negative changed newline conventions"
      writeGTX db stored
      rewritten <- TIO.readFile db
      unless (parseGTX rewritten == stored && not ("\n" `T.isInfixOf` T.replace nl "" rewritten)) $
        error "normalization changed fields or newline conventions"

      -- A CRLF separator inside the abstract must not create a second,
      -- otherwise perfectly readable record in either output convention.
      let embedded = "first\r\n---\r\n/extra\r\nTitle\r\nA\r\n2020\r\n2021\r\n\r\ntag\r\nlast"
          safe = "first\n&#45;--\n/extra\nTitle\nA\n2020\n2021\n\ntag\nlast\n"
          example body = ("Example","","2021","2022",[],["tag"],body)
      writeGTX db [("/written",example embedded)]
      appendLinkMetadata "/appended" (example embedded)
      roundTrip <- readGTXFast db
      unless (roundTrip == [(k,example safe) | k <- ["/written","/appended"]]) $
        error "CRLF in the abstract created a GTX record or changed a field"

  -- Neither writer may trim away the evidence or touch the destination first.
  withSystemTempDirectory "gtx-keys" $ \dir -> withCurrentDirectory dir $ do
    createDirectory "metadata"
    let url = "/trailing "
        item = ("", "", "", "", [], [], "")
        checkWrite path action = do
          result <- try action :: IO (Either ErrorCall ())
          exists <- doesFileExist path
          case result of
            Left e | path `isInfixOf` displayException e && not exists -> pure ()
            _ -> error $ "Expected URL validation before writing " ++ path
    checkWrite "test.gtx" $ writeGTX "test.gtx" [(url, item)]
    checkWrite "metadata/auto.gtx" $ appendLinkMetadata url item

    -- A database may become empty: 0 records are a zero-byte file, which reads back as 0 records, & can be appended to.
    let entry = ("Title", "", "2020", "2021-01-01", [], ["tag"], "<p>Abstract.</p>")
    writeGTX "metadata/auto.gtx" [("/only", entry)]
    writeGTX "metadata/auto.gtx" []
    emptied <- TIO.readFile "metadata/auto.gtx"
    unless (T.null emptied) $ error $ "Expected a zero-byte file for 0 records, got: " ++ show emptied
    none <- readGTXFast "metadata/auto.gtx"
    unless (null none) $ error "An emptied GTX file should read back as 0 records"
    appendLinkMetadata "/appended" entry
    appended <- readGTXFast "metadata/auto.gtx"
    unless (map fst appended == ["/appended"]) $ error $ "Appending to an emptied GTX file: " ++ show (map fst appended)
    -- Validate after whitespace and line-break normalization, before
    -- replacing a file or appending anything to the end of it.
    let db = "metadata/auto.gtx"
        rejected field action = do
          before <- TIO.readFile db
          result <- try action :: IO (Either ErrorCall ())
          after <- TIO.readFile db
          case result of
            Left e | before == after, field `isInfixOf` displayException e,
                     db `isInfixOf` displayException e -> pure ()
            _ -> error $ "failed to reject invalid " ++ field ++ " before writing"
    let badID = ("Title","","2020","2021",[("id","valid"),("id","bad/id")],[],"")
    rejected "id" $ writeGTX db [("/first",entry),("/bad",badID)]
    rejected "id" $ appendLinkMetadata "/bad" badID
    forM_ ["---"," --- ","\n---\r\n"] $ \separator -> do
      let badTitle = (separator,"","2020","2021",[],[],"")
          badTags = ("Title","","2020","2021",[],[separator],"")
      rejected "title" $ writeGTX db [("/first",entry),("/bad",badTitle)]
      rejected "tags" $ appendLinkMetadata "/bad" badTags
      rejected "title" $ appendLinkMetadata "/bad" badTitle
    let withBody body = ("Title","","2020","2021",[],[],body)
    writeGTX db [("/first",withBody " ---\ntext\n---  "),("/second",entry)]
    appendLinkMetadata "/last" (withBody " --- ")
    roundtrip <- readGTXFast db
    unless (roundtrip == [("/first",withBody "&#45;--\ntext\n&#45;--\n"),
                          ("/second",("Title","","2020","2021-01-01",[],["tag"],"<p>Abstract.</p>\n")),
                          ("/last",withBody "&#45;--\n")]) $ error "GTX boundary escape changed a record"
    -- cache cleanup, when every automatic entry has since been curated:
    writeGTX "metadata/auto.gtx" [("/a", entry), ("/b", entry), ("/a", entry)]
    rewriteLinkMetadata [("/a", entry)] [("/b", entry)] "metadata/auto.gtx"
    cleaned <- TIO.readFile "metadata/auto.gtx"
    unless (T.null cleaned) $ error $ "Expected cache cleanup to leave a zero-byte file, got: " ++ show cleaned
    -- missing is not empty:
    absent <- try (readGTXFast "metadata/absent.gtx" >>= evaluate . length) :: IO (Either IOError Int)
    case absent of
      Left _ -> pure ()
      Right _ -> error "A missing GTX file read as an empty database"

  let doi = "10.1234/foo"
      ident = "author-2024"
      both = [("doi", doi), ("id", ident)]
  forM_ [("", []), ("  ", []), ("[]", []), (doi, [("doi", doi)]), (ident, [("id", ident)]),
         (doi ++ " " ++ ident, both), (ident ++ "\t" ++ doi, both),
         ("[(\"note\",\"keep me\"),(\"id\",\"author-2024\")]", [("note", "keep me"), ("id", ident)])] $
    \(field, expected) -> unless (readField field == expected) $ error $ "Misparsed field: " ++ show field
  forM_ ["bad!", "2024", "first second", "10.1/a 10.2/b", "first 10.1/a second",
         "first bad!", "10.1/a bad!", "bad! 10.1/a", "bad! worse!"] $ \field -> do
    result <- try (evaluate $ length $ show $ readField field) :: IO (Either ErrorCall Int)
    case result of
      Left e | field `isInfixOf` displayException e && "/test-record" `isInfixOf` displayException e -> pure ()
      _ -> error $ "Expected a contextual GTX error for " ++ show field ++ ", got " ++ show result
