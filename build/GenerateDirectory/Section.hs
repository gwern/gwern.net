{-# LANGUAGE OverloadedStrings #-}
module GenerateDirectory.Section (SectionIDs, allocateSectionIDs, sectionIDFor,
                                  uniqueDirectoryEntries) where

import Data.Containers.ListUtils (nubOrdOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Utils (tshow)
import LinkID (generateID)
import LinkMetadataTypes (Metadata, MetadataItem, Path)

type SectionIDs = M.Map Path T.Text

-- A physical file and a tagged/fallback URL can resolve to the same annotation.
-- Keep its first entry before sorting/partitioning, rather than rendering it twice.
-- Preserve the first available bibliography if the first alias has none; two
-- nonempty alternatives retain the first. Do not merge or replace metadata.
uniqueDirectoryEntries :: [(Path, a, Path)] -> [(Path, a, Path)] -- (URL, metadata, URL of its link-bibliography fragment or "")
uniqueDirectoryEntries entries =
  [(url, metadata, M.findWithDefault bibliography url bibliographies)
  | (url, metadata, bibliography) <- nubOrdOn (\(url, _, _) -> url) entries]
  where
    bibliographies = M.fromListWith (\new old -> if T.null old then new else old)
      [(url, bibliography) | (url, _, bibliography) <- entries]

-- Allocate only generated directory headings, in their final document order.
-- Reserve all natural IDs first, so a collision cannot steal a later entry's
-- existing suffix. The same URL map supplies Sort By Magic transclusion targets.
allocateSectionIDs :: Metadata -> [(Path, MetadataItem)] -> SectionIDs
allocateSectionIDs metadata items = allocate fixedIDs M.empty bases
  where
    bases = [(url, generateID metadata url author date)
            | (url, (_, author, date, _, _, _, _)) <- nubOrdOn fst items]
    fixedIDs = S.singleton "link-bibliography-section"
    reserved = S.union fixedIDs $ S.fromList [base <> "-section" | (_, base) <- bases]
    allocate _ assigned [] = assigned
    allocate used assigned ((url, base) : remaining)
      | T.null base = error ("GenerateDirectory.Section: empty generated ID for " ++ T.unpack url)
      | otherwise =
          let natural = base <> "-section"
              available n = let candidate = base <> "-" <> tshow n <> "-section"
                            in if candidate `S.member` used || candidate `S.member` reserved
                               then available (n + 1) else candidate
              ident = if natural `S.member` used then available (2 :: Int) else natural
          in allocate (S.insert ident used) (M.insert url ident assigned) remaining

sectionIDFor :: SectionIDs -> Path -> T.Text
sectionIDFor sectionIDs url = case M.lookup url sectionIDs of
  Just ident -> ident
  Nothing -> error ("GenerateDirectory.Section: no generated section for " ++ T.unpack url)
