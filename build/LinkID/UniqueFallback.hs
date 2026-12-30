{-# LANGUAGE OverloadedStrings #-}

module LinkID.UniqueFallback (annotateUniqueFallbackLinks, annotateUniqueFallbackLinksWith) where

import Control.Monad.State.Strict (evalState, get, put, runState, State)
import Data.Char (toLower)
import Data.Functor.Identity (runIdentity)
import qualified Data.Map.Strict as M (empty, findWithDefault, insert, lookup, member, notMember, Map)
import qualified Data.Set as Set (fromList, insert, member, notMember, union, Set)
import qualified Data.Text as T (isPrefixOf, map, null, replicate, toLower, Text)

import Text.HTML.TagSoup (parseTags, Tag(TagOpen))

import Text.Pandoc (Attr, Block(CodeBlock, Div, Figure, Header, RawBlock, Table), Cell(Cell), Format(Format), Inline(Code, Image, Link, RawInline, Span),
                    Pandoc, Row(Row), TableBody(TableBody), TableFoot(TableFoot), TableHead(TableHead))
import Text.Pandoc.Walk (query, walkM)

import Utils (tshow)

-- The annotator changes attributes/targets only, preserving the number and order
-- of Link nodes. Its Bool records a newly assigned fallback ID, not an ID pattern.
-- The pure entry point is useful when no later pass removes or copies links.
annotateUniqueFallbackLinks :: (Inline -> (Inline, Bool)) -> Pandoc -> Pandoc
annotateUniqueFallbackLinks annotate = runIdentity . annotateUniqueFallbackLinksWith annotate pure

-- Carry provenance through passes that may remove links (notably heading
-- self-linking). Temporary IDs are chosen outside the complete assigned-ID set;
-- they are in-memory placeholders, never new HTML attributes. Allocate only
-- surviving fallback links after the callback, preserving the first base ID.
-- The callback must retain native Link nodes for surviving links, and must not
-- copy their temporary IDs into references. All placeholders are removed here.
annotateUniqueFallbackLinksWith :: Monad m => (Inline -> (Inline, Bool)) -> (Pandoc -> m Pandoc) -> Pandoc -> m Pandoc
annotateUniqueFallbackLinksWith annotate finish doc = do
    finished <- finish tagged
    return $ allocateFinished finished
  where
    (annotated, candidates) = runState (walkM prepare doc) []
    assigned = query linkIDs annotated ++ query nonLinkIDs annotated ++ query blockIDs annotated
    -- Colons cannot be introduced by the later heading-ID sanitizer, which
    -- deletes them. Extend the prefix if an authored/metadata ID already uses it.
    prefix = head [p | n <- [1 :: Int ..], let p = "_gwern:fallback:" <> T.replicate n ":",
                       not $ any (T.isPrefixOf p) assigned]
    (tagged, (_, origins, _)) = runState (walkM tag annotated) (reverse candidates, M.empty, 1)

    prepare :: Inline -> State [Bool] Inline
    prepare x = case annotate x of
        (y@Link{}, fresh) -> do
            flags <- get
            put (fresh : flags)
            return y
        (y, _) -> return y

    tag :: Inline -> State ([Bool], M.Map T.Text T.Text, Int) Inline
    tag x@(Link (ident, classes, kvs) label target) = do
        (flags, provenance, n) <- get
        case flags of
            [] -> error "LinkID.UniqueFallback.annotateUniqueFallbackLinksWith: annotator changed the number of links"
            fresh : rest
                | not fresh -> put (rest, provenance, n) >> return x
                | otherwise -> let marker = prefix <> tshow n in do
                    put (rest, M.insert marker ident provenance, n + 1)
                    return $ Link (marker, classes, kvs) label target
    tag x = return x

    allocateFinished :: Pandoc -> Pandoc
    allocateFinished finished =
        let protected = Set.fromList $ query nonLinkIDs finished ++ query blockIDs finished ++
                            filter (`M.notMember` origins) (query linkIDs finished)
            reserved = Set.union protected $ Set.fromList $
                map (\ident -> M.findWithDefault ident ident origins) $ query linkIDs finished
            allocate :: Inline -> State (Set.Set T.Text, M.Map T.Text Int) Inline
            allocate x@(Link (marker, classes, kvs) label target) = case M.lookup marker origins of
                Nothing -> return x
                Just ident -> do
                    (used, next) <- get
                    if ident `Set.notMember` used
                      then do
                        put (Set.insert ident used, next)
                        return $ Link (ident, classes, kvs) label target
                      else do
                        let available n =
                                let candidate = ident <> "-" <> tshow n
                                in if candidate `Set.member` reserved || candidate `Set.member` used
                                     then available (n + 1)
                                     else (candidate, n + 1)
                            (unique, following) = available $ M.findWithDefault 2 ident next
                        put (Set.insert unique used, M.insert ident following next)
                        return $ Link (unique, classes, kvs) label target
            allocate x = return x
            result = evalState (walkM allocate finished) (protected, M.empty)
        in if any (`M.member` origins) (query linkIDs result ++ query nonLinkIDs result ++ query blockIDs result)
             then error "LinkID.UniqueFallback.annotateUniqueFallbackLinksWith: a temporary link ID escaped into a non-Link node"
             else result

    attrIDs :: Attr -> [T.Text]
    attrIDs (ident, _, _) = [ident | not $ T.null ident]
    linkIDs :: Inline -> [T.Text]
    linkIDs (Link attr _ _) = attrIDs attr
    linkIDs _ = []
    nonLinkIDs :: Inline -> [T.Text]
    nonLinkIDs (Code attr _) = attrIDs attr
    nonLinkIDs (Image attr _ _) = attrIDs attr
    nonLinkIDs (Span attr _) = attrIDs attr
    nonLinkIDs (RawInline (Format format) html) | T.toLower format == "html" = rawIDs html
    nonLinkIDs _ = []
    blockIDs :: Block -> [T.Text]
    blockIDs (Header _ attr _) = attrIDs attr
    blockIDs (CodeBlock attr _) = attrIDs attr
    blockIDs (Div attr _) = attrIDs attr
    blockIDs (Figure attr _ _) = attrIDs attr
    blockIDs (Table attr _ _ (TableHead headAttr headRows) bodies (TableFoot footAttr footRows)) =
        concatMap attrIDs [attr, headAttr, footAttr] ++ concatMap rowIDs (headRows ++ footRows) ++
        concatMap (\(TableBody bodyAttr _ rows cells) -> attrIDs bodyAttr ++ concatMap rowIDs (rows ++ cells)) bodies
    blockIDs (RawBlock (Format format) html) | T.toLower format == "html" = rawIDs html
    blockIDs _ = []
    rowIDs (Row attr cells) = attrIDs attr ++ concatMap (\(Cell cellAttr _ _ _ _) -> attrIDs cellAttr) cells
    rawIDs html = [ident | TagOpen _ attrs <- parseTags html,
                          (key, ident) <- attrs, T.map toLower key == "id", not $ T.null ident]
