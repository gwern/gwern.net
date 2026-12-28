{-# LANGUAGE RoleAnnotations #-}
-- Pin the payload type to its file. This changes no on-disk bytes.
module BinaryCache (cacheFile, cachePath, decodeExact, readCache, readUsing, requireCache, saveCache, CacheFile) where

import Control.Exception (evaluate)
import Control.Monad ((>=>))
import Data.Binary (decodeOrFail, encode, Binary)
import qualified Data.ByteString.Lazy as BL (hGetContents, hPut, null, ByteString)
import System.Directory (renameFile)
import System.FilePath (takeDirectory)
import System.IO (hClose, withBinaryFile, IOMode(ReadMode))

import System.IO.Temp (withTempFile)

type role CacheFile nominal
newtype CacheFile a = CacheFile FilePath

cacheFile :: FilePath -> CacheFile a
cacheFile = CacheFile

cachePath :: CacheFile a -> FilePath
cachePath (CacheFile path) = path

decodeExact :: Binary a => BL.ByteString -> Either String a
decodeExact bytes = case decodeOrFail bytes of
  Left (_, _, message) -> Left message
  Right (rest, offset, value)
    | BL.null rest -> Right value
    | otherwise -> Left ("trailing bytes at offset " ++ show offset)

-- Force the decode verdict inside the handle's scope, including on errors.
readUsing :: (BL.ByteString -> Either String a) -> FilePath -> IO (Either String a)
readUsing decode path = withBinaryFile path ReadMode (BL.hGetContents >=> evaluate . decode)

readCache :: Binary a => CacheFile a -> IO (Either String a)
readCache = readUsing decodeExact . cachePath

-- Ownership and recovery data must be intact before any destructive cleanup.
requireCache :: Binary a => CacheFile a -> IO a
requireCache file = do
  result <- readCache file
  either (\reason -> fail ("Invalid " ++ cachePath file ++ ": " ++ reason)) pure result

saveCache :: Binary a => CacheFile a -> a -> IO ()
saveCache file value = withTempFile (takeDirectory dst) ".cache.tmp" $ \tmp handle -> do
  BL.hPut handle (encode value)
  hClose handle
  renameFile tmp dst
  where dst = cachePath file
