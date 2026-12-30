-- Indexed matching for app/Command/RedirectGuesser.hs. Distances count Haskell Chars,
-- preserving the original edit-distance package's Unicode semantics.
{-# LANGUAGE DeriveGeneric, NoOverloadedStrings #-} -- `NoOverloadedStrings`: `~/.ghci` turns it on globally, which makes ``c `elem` "abc"`` here ambiguous in GHCi (but not in Cabal)
module RedirectGuesser (bestChecked, buildRuleIndex, checkBatch, destination, emittedPattern, parseRuleLine, proposals, redirectGuesserTest, rejections,
                        reviewChecked, Checked, Evidence(..), Origin(ruleFile, ruleLine, ruleSource, spelling),
                        RedirectMatch(Ambiguous, Missing, Unique), RequestPattern(ExactRequest, PdfPrefix), RuleLine(Active), Source(Pattern)) where

import Control.DeepSeq (NFData(rnf))
import Control.Monad (guard, replicateM)
import Data.Char (isAlphaNum, isAscii, isSpace)
import qualified Data.IntMap.Strict as IM (findWithDefault, fromListWith, IntMap)
import Data.List (foldl', isPrefixOf, isSuffixOf, stripPrefix, tails)
import qualified Data.List.NonEmpty as NE (fromList, NonEmpty)
import qualified Data.Map.Strict as M (findWithDefault, fromListWith, toList, unionWith, Map)
import qualified Data.Set as S (empty, fromList, insert, member, singleton, toAscList, union)
import GHC.Generics (Generic)
import System.FilePath (takeFileName)

import Text.EditDistance (defaultEditCosts, levenshteinDistance)

-- Preserve both the nginx spelling and the decoded lookup key. Pattern
-- comparisons are hints only. This tool never executes PCRE from the maps.
data Source = Literal String | Pattern String deriving (Eq, Ord, Show, Generic)
instance NFData Source
data Origin = Origin { ruleFile :: FilePath, ruleLine :: Int, spelling :: String, ruleSource :: Source }
    deriving (Eq, Ord, Show, Generic)
instance NFData Origin
data Rule = Rule { origin :: Origin, destination :: String, suffix :: String } deriving Generic
instance NFData Rule
data RuleLine = Disabled | Unsupported | Active Rule

-- Admit only a single, quoted, anchored mapping to a static destination.
-- In particular, copying a capture substitution into a new rule is unsafe.
parseRuleLine :: FilePath -> Int -> String -> RuleLine
parseRuleLine file n line = case dropWhile isSpace line of
  "" -> Disabled
  '#':_ -> Disabled
  text -> maybe Unsupported Active $ do
    (key,rest) <- quoted text
    separator:_ <- pure rest
    guard (isSpace separator)
    let tailText = dropWhile isSpace rest
    (target,after) <- quoted tailText
    ';':comment <- pure (dropWhile isSpace after)
    guard (case dropWhile isSpace comment of "" -> True; '#':_ -> True; _ -> False)
    guard (not (null target) && '$' `notElem` target)
    body <- stripPrefix "~^" key
    '$':rev <- pure (reverse body)
    -- The final dollar must be an anchor, not an escaped character.
    guard (not (null rev) && even (length (takeWhile (== '\\') rev)))
    let patternText = reverse rev
        source = maybe (Pattern patternText) Literal (literal patternText)
        raw = take (length text - length rest) text
    pure (Rule (Origin file n raw source) target (drop 1 tailText))
  where
    quoted ('"':xs) = scan [] xs
    quoted _ = Nothing
    -- nginx removes one layer of quoting before the regex is compiled.
    -- An ordinary PCRE escape such as \. survives unchanged.
    scan acc ('"':xs) = Just (reverse acc,xs)
    scan acc ('\\':c:xs)
      | c `elem` "\\\"'" = scan (c:acc) xs
      | c `elem` "nrt" = Nothing
      | otherwise = scan (c:'\\':acc) xs
    scan acc (c:xs) = scan (c:acc) xs
    scan _ [] = Nothing

literal :: String -> Maybe String
literal [] = Just []
literal ('\\':c:xs) | isAscii c && not (isAlphaNum c) = (c:) <$> literal xs
literal (c:xs) | c `notElem` "\\.^$|?*+()[]{}" = (c:) <$> literal xs
literal _ = Nothing

type Rules = [Rule]
data RedirectIndex = RedirectIndex !(String -> String) !(M.Map FilePath [FilePath]) !(M.Map String Rules) !(IM.IntMap [(String,Rules)]) !(M.Map RequestPattern [String])

instance NFData RedirectIndex where
  rnf (RedirectIndex _ files exact buckets edges) = rnf files `seq` rnf exact `seq` rnf buckets `seq` rnf edges

buildIndex :: [(FilePath,FilePath)] -> [(String,String)] -> RedirectIndex
buildIndex files redirects = buildRuleIndex id files
    [Rule (Origin "" 0 key (Literal key)) (takeWhile (/='"') target) target | (key,target) <- redirects]

buildRuleIndex :: (String -> String) -> [(FilePath,FilePath)] -> Rules -> RedirectIndex
buildRuleIndex normalize files redirects = RedirectIndex normalize fileMap exact buckets edges
  where
    edges = M.fromListWith (++) [(key,[requestKey (destination r)]) | r <- redirects,
                                  Just key <- [activePattern (ruleSource (origin r))]]
    fileMap = M.fromListWith (++) [(name,[path]) | (name,path) <- reverse files]
    sourceKey r = case ruleSource (origin r) of Literal k -> k; Pattern k -> k
    exact = M.fromListWith (++) [(normalize (sourceKey r),[r]) | r <- redirects]
    buckets = IM.fromListWith (++) [(length source, [(source,rules)]) | (source,rules) <- M.toList exact]

data Evidence = Basename | ExactRule Origin | NormalizedRule Origin | PatternHint Origin | NearbyRule Int Origin
    deriving (Eq, Ord, Show, Generic)
instance NFData Evidence
type Candidate = (String, NE.NonEmpty Evidence)
data RedirectMatch = Missing | Unique Candidate | Ambiguous Candidate Candidate [Candidate] deriving (Eq, Show)

-- Carry decoded destinations alongside nginx spelling through both modes.
-- Only checked proposals may be ranked or emitted.
data Proposal = Proposal String Evidence (Int,String,String) deriving Generic
instance NFData Proposal
data Checked = Checked [Proposal] [(String,String)]

proposals :: RedirectIndex -> String -> [Proposal]
proposals index@(RedirectIndex normalize files exact _ _) err
  | null direct = [Proposal (destination r) (NearbyRule d (origin r)) (d,key,suffix r)
                  | (d,key,rules) <- nearest index (normalize err), r <- rules]
  | otherwise = direct
  where
    classify o = case ruleSource o of
      Pattern _ -> PatternHint o
      Literal key | key == err -> ExactRule o
                  | otherwise -> NormalizedRule o
    direct = [Proposal path Basename (0,err,path ++ "\";") | path <- M.findWithDefault [] (takeFileName err) files] ++
             [Proposal (destination r) (classify (origin r)) (0,err,suffix r)
             | r <- M.findWithDefault [] (normalize err) exact]

-- nginx matches $request_uri, including queries, case and percent spelling.
-- Fragments never reach the server. A generated PDF rule also matches any
-- suffix, so even a different query on the same PDF would redirect forever.
requestKey :: String -> String
requestKey target = takeWhile (/='#') $ case
  ["/" ++ path | prefix <- ["https://gwern.net/", "http://gwern.net/", "//gwern.net/"],
                 Just path <- [stripPrefix prefix target]] of
  local:_ -> local
  [] -> target

-- Represent precisely the two shapes the writer emits. An existing
-- literal .pdf mapping can still be exact (without the trailing .*).
data RequestPattern = ExactRequest String | PdfPrefix String deriving (Eq, Ord, Generic)
instance NFData RequestPattern

emittedPattern :: String -> RequestPattern
emittedPattern request =
  let path = takeWhile (`notElem` "?#") request
  in if ".pdf" `isSuffixOf` path then PdfPrefix path else ExactRequest request

activePattern :: Source -> Maybe RequestPattern
activePattern (Literal key) = Just (ExactRequest key)
activePattern (Pattern pat) = do
  -- Only accept the writer's escaped, literal prefix. Other regexes
  -- are still suggestions for manual review, never executable input.
  rev <- stripPrefix "*." (reverse pat)
  path <- literal (reverse rev)
  guard (".pdf" `isSuffixOf` path)
  pure (PdfPrefix path)

-- Enumerate matching keys in the index instead of scanning every rule
-- per hop. The nginx wildcard also covers tails other than query strings.
matchingKeys :: String -> [RequestPattern]
matchingKeys key = ExactRequest key :
  [PdfPrefix (take (n+4) key) | (n,rest) <- zip [0..] (tails key), ".pdf" `isPrefixOf` rest]

checkBatch :: RedirectIndex -> [(String,[Proposal])] -> [(String,Checked)]
checkBatch (RedirectIndex _ _ _ _ active) rows = [(err,check err candidates) | (err,candidates) <- rows]
  where
    edges = M.unionWith (++) active $ M.fromListWith (++)
      [(emittedPattern (requestKey err),[requestKey target]) | (err,ps) <- rows, Proposal target _ _ <- ps]
    check err ps =
      let source = emittedPattern (requestKey err)
          matches key = source `elem` matchingKeys key
          next key = concatMap (\k -> M.findWithDefault [] k edges) (matchingKeys key)
          reaches _ [] = False
          reaches seen (k:ks)
            | matches k = True
            | k `S.member` seen = reaches seen ks
            | otherwise = reaches (S.insert k seen) (next k ++ ks)
          decide p@(Proposal target _ _) (ok,bad)
            | matches key = (ok,(target,"self") : bad)
            | reaches S.empty [key] = (ok,(target,"cycle") : bad)
            | otherwise = (p:ok,bad)
            where key = requestKey target
          (accepted,rejected) = foldr decide ([],[]) ps
      in Checked accepted (S.toAscList $ S.fromList rejected)

rejections :: Checked -> [(String,String)]
rejections (Checked _ bad) = bad

reviewChecked :: Checked -> RedirectMatch
reviewChecked (Checked accepted _) =
  case M.toList (M.fromListWith S.union [(target,S.singleton why) | Proposal target why _ <- accepted]) of
    [] -> Missing
    [a] -> Unique (candidate a)
    a:b:rest -> Ambiguous (candidate a) (candidate b) (map candidate rest)
  where candidate (target,reasons) = (target,NE.fromList (S.toAscList reasons))

-- Preserve file traversal order, then prefer literal matches to normalized
-- rules, with the existing lexicographic tie break within each tier.
bestChecked :: Checked -> Maybe (Int,String,String)
bestChecked (Checked [] _) = Nothing
bestChecked (Checked (Proposal _ Basename result:_) _) = Just result
bestChecked (Checked accepted _) = Just $ snd $ minimum
  [(priority why,result) | Proposal _ why result <- accepted]
  where priority (ExactRule _) = False
        priority _ = True

checkOne :: RedirectIndex -> String -> Checked
checkOne index err = case checkBatch index [(err,proposals index err)] of
  [(_,result)] -> result
  _ -> error "RedirectGuesser.checkBatch: expected one result"

bestMatch :: RedirectIndex -> String -> Maybe (Int,String,String)
bestMatch index = bestChecked . checkOne index

nearest :: RedirectIndex -> String -> [(Int,String,Rules)]
nearest (RedirectIndex _ _ _ buckets _) err = foldl' search [] candidates
  where
    size = length err
    candidates = [(n,source,rules) | n <- [size-2 .. size+2]
                                   , (source,rules) <- IM.findWithDefault [] n buckets]
    search best (n,source,rules) =
      let limit = case best of [] -> 2; (d,_,_):_ -> d
          distance = distanceWithin limit size err n source
          candidate = (distance,source,rules)
      in case compare distance limit of
           GT -> best
           EQ -> candidate : best
           LT -> [candidate]

-- Return the exact distance when it is <= budget, otherwise the sentinel 3.
-- A common prefix can be matched for free. At the first mismatch, the three
-- possible edits exhaust the Levenshtein recurrence. With a fixed budget <= 2,
-- branching has at most 3^2 leaves, while length bounds prune impossible edits.
-- This avoids computing distances beyond the acceptance threshold or building
-- new strings; matching prefixes only traverse existing list tails.
distanceWithin :: Int -> Int -> String -> Int -> String -> Int
distanceWithin budget sizeA a sizeB b
  | abs (sizeA-sizeB) > budget = 3
  | otherwise = case (a,b) of
      ([],_) -> sizeB
      (_,[]) -> sizeA
      (x:xs,y:ys)
        | x == y -> distanceWithin budget (sizeA-1) xs (sizeB-1) ys
        | budget == 0 -> 3
        | otherwise ->
            let lowerBound = max 1 (abs (sizeA-sizeB))
                substitution = 1 + distanceWithin (budget-1) (sizeA-1) xs (sizeB-1) ys
                deletion = 1 + distanceWithin (budget-1) (sizeA-1) xs sizeB b
                insertion = 1 + distanceWithin (budget-1) sizeA a (sizeB-1) ys
            in if substitution == lowerBound then substitution
               else if deletion == lowerBound then deletion
               else min 3 (min substitution (min deletion insertion))

-- testing: exhaustive short-string comparisons against the original library,
-- including all budgets and Unicode; explicit ranking and basename regressions.
redirectGuesserTest :: [String]
redirectGuesserTest = distanceFailures ++ matchFailures
  where
    samples = concatMap (`replicateM` "ab") [0..6] ++
              ["é", "e\x0301", "😀", "a😀b", "a猫b", "/café", "/cafe\x0301"]
    pairs = [(a,b) | a <- samples, b <- samples] ++
            [(replicate n 'a', replicate (n+delta) 'a') | n <- [63,64,65,128], delta <- [-3..3]] ++
            [(replicate 128 'a' ++ "bc" ++ replicate 128 'a', replicate 128 'a' ++ "cb" ++ replicate 128 'a')
            , ("x" ++ replicate 128 'a', replicate 128 'a' ++ "x")
            , (replicate 64 'a' ++ "xyz" ++ replicate 64 'b', replicate 64 'a' ++ "uvw" ++ replicate 64 'b')
            , (replicate 63 'a' ++ "😀", replicate 63 'a' ++ "猫")]
    distanceFailures =
      [ "RedirectGuesser.distanceWithin: " ++ show (budget,a,b,actual,expected)
      | (a,b) <- pairs
      , let reference = levenshteinDistance defaultEditCosts a b
      , budget <- [0..2]
      , let expected = if reference <= budget then reference else 3
      , let actual = distanceWithin budget (length a) a (length b) b
      , actual /= expected]
    files = [("same.pdf","/z/first.pdf"), ("same.pdf","/a/second.pdf")]
    redirects = [("/requested/same.pdf","/redirect\";")
                , ("/cab","/z\";"), ("/cab","/a\";"), ("/bat","/b\";")
                , ("/abc","/abc\";"), ("/a😀b","/emoji\";"), ("","/empty\";")]
    index = buildIndex files redirects
    fixtures = [("/requested/same.pdf", Just (0,"/requested/same.pdf","/z/first.pdf\";"))
               , ("/missing/same.pdf?q", Nothing)
               , ("/cab", Just (0,"/cab","/a\";"))
               , ("/cxb", Just (1,"/cab","/a\";"))
               , ("/cat", Just (1,"/bat","/b\";"))
               , ("/ab", Just (1,"/abc","/abc\";"))
               , ("/axy", Just (2,"/abc","/abc\";"))
               , ("/xyz", Nothing)
               , ("/abc12", Just (2,"/abc","/abc\";"))
               , ("/abc123", Nothing)
               , ("/a猫b", Just (1,"/a😀b","/emoji\";"))
               , ("", Just (0,"","/empty\";"))]
    matchFailures = ["RedirectGuesser.bestMatch: " ++ show (err,actual,expected)
                    | (err,expected) <- fixtures
                    , let actual = bestMatch index err
                    , actual /= expected]
