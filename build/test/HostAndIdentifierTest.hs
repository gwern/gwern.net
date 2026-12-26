-- | The 2 standalone checks which live in library modules (they are also part of `testAll`): `TestHost.testHost`
-- (`Utils.host` results & warnings) and `TestIdentUniquefy.testIdentUniquefy` (generated annotation identifiers).
-- Exits with status 1 if either reports a problem. Quiet on success.
module HostAndIdentifierTest (main) where

import Test (exitIfRed)
import TestHost (testHost)
import TestIdentUniquefy (testIdentUniquefy)

main :: IO ()
main = exitIfRed (testHost >> testIdentUniquefy)
