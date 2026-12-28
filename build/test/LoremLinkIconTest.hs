{-# LANGUAGE OverloadedStrings #-}
-- Every link-icon must be shown by some link in </lorem-link>, the page where link-icons are checked by eye.
--
-- Its links go stale silently: a link replaced by a copy elsewhere (eg. cell.com → PMC, or a dead page → the Internet Archive)
-- still works, but shows a different icon. The expected icons are those of the unit-tests in `Config.LinkIcon`, so adding a
-- rule (& its unit-test) requires adding an example to the page.
module LoremLinkIconTest (main) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M (difference, fromList, fromListWith, toList)
import qualified Data.Text as T (head, isPrefixOf, null, replace, unpack, Text)
import qualified Data.Text.IO as TIO (readFile)

import Query (extractLinks)

import Config.LinkIcon (linkIconRules, linkIconTestUnitsText)
import qualified Config.Misc as C (root)

main :: IO ()
main = do
  page <- TIO.readFile (C.root ++ "lorem-link.md")
  let missing = missingIcons page
  unless (null missing) $ fail $ unlines $
    "Link-icons with no example in /lorem-link (a stale link there?); icon : unit-test URL:" :
    [T.unpack (icon <> " : " <> url) | (icon, url) <- missing]
  -- the check itself: without its 1 cell.com link, the page must fail
  let stale = T.replace "https://www.cell.com/" "https://pmc.ncbi.nlm.nih.gov/" page
  unless (map fst (missingIcons stale) == ["CELL"]) $ fail ("stale cell.com link not detected: " ++ show (missingIcons stale))

missingIcons :: T.Text -> [(T.Text, T.Text)]
missingIcons page = [(icon, url) | ((icon, _), url) <- M.toList (expected `M.difference` shown)]
  where
    shown = M.fromList [(iconOf url, ()) | url <- extractLinks True page, checkable url]
    expected = M.fromListWith (\_ old -> old) [((icon, kind), url) | (url, icon, kind, _) <- linkIconTestUnitsText, icon /= "", checkable url]
    iconOf url = let (icon, kind, _) = linkIconRules url in (icon, kind)
    -- site-internal links (backlinks, similar-links, link-bibliographies, anchors) get their icons from the site's own code
    checkable url = not (T.null url) && T.head url `notElem` ['#', '!', '$', '₿'] &&
                    not (any (`T.isPrefixOf` url) ["/metadata/", "/design#"])
