-- Detect cycles in graphs (such as lists of rewrite rules)
module Cycle (assertCycleLess, cycleExists, findCycles, isCycleLess, testCycleDetection, testInfixRewriteLoops) where

import Data.Graph (stronglyConnComp, SCC(CyclicSCC))
import qualified Data.Map.Strict as M (fromList, fromListWith, lookup, toList, Map)
import qualified Data.Set as S (fromList, intersection, singleton, toList, union, Set)

import Utils (fixedPoint)

import qualified Config.Misc as C (cycleTestCases)

-- simple test for infinite loops in infix string rewrites: we take the list of before → after rewrites, and we try to rewrite the 'before'
-- using some given function. If it infinite-loops...
testInfixRewriteLoops :: (Show a, Eq a, Ord a) => [(a,a)] -> (a -> a) -> [(a,a,a)]
testInfixRewriteLoops rewrites f = foldr check [] (reverse rewrites)
  where
    -- Test.testAll counts the results. Yield each list cell only after the
    -- normalizer has reached a fixed point or reported non-convergence.
    check (before, after) rest =
      let result = fixedPoint f before
      in result `seq` ((before, after, result) : rest)

assertCycleLess :: (Ord a, Show a) => String -> [(a,a)] -> IO ()
assertCycleLess label xs =
  case findCycles xs of
    []  -> pure ()
    bad -> error (label ++ ": rewrite-rule cycle(s): " ++ show bad)

isCycleLess :: (Eq a, Ord a, Show a) => [(a,a)] -> [(a,a)]
isCycleLess xs = if not (cycleExists xs) then xs else
  error ("Cycle.isCycleLess: Association list of rewrite-rules has cycles! Errors related to:" ++ show (findCycles xs))

-- stronglyConnComp requires one vertex per key. Collect all outgoing
-- rewrites before building vertices, including duplicate source keys.
newtype RewriteGraph a = RewriteGraph (M.Map a (S.Set a))

rewriteGraph :: Ord a => [(a,a)] -> RewriteGraph a
rewriteGraph edges = RewriteGraph $ M.fromListWith S.union [(x,S.singleton y) | (x,y) <- edges]

cyclicComponents :: Ord a => RewriteGraph a -> [[a]]
cyclicComponents (RewriteGraph graph) =
  [nodes | CyclicSCC nodes <- stronglyConnComp [(x,x,S.toList ys) | (x,ys) <- M.toList graph]]

cycleExists :: Ord a => [(a,a)] -> Bool
cycleExists = not . null . cyclicComponents . rewriteGraph

-- An edge is on a cycle exactly when its endpoints share a cyclic
-- component. Return every such rule once, in stable order.
findCycles :: Ord a => [(a,a)] -> [(a,a)]
findCycles edges =
  let graph@(RewriteGraph adjacency) = rewriteGraph edges
      members = M.fromList [(x,group) | nodes <- cyclicComponents graph,
                                        let group = S.fromList nodes, x <- nodes]
  in [(x,y) | (x,ys) <- M.toList adjacency, Just group <- [M.lookup x members],
              y <- S.toList (S.intersection ys group)]

-- `cycleExists` testsuite:
testCycleExists :: [([(Int,Int)], Bool)] -> [[(Int,Int)]]
testCycleExists testCases = [ rules | (rules, expected) <- testCases, cycleExists rules /= expected]
testCycleDetection :: [[(Int,Int)]]
testCycleDetection = testCycleExists C.cycleTestCases
