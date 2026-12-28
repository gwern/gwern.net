{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Example URLs for the live-link ('link-live') verdicts of `Config.LinkLive`, fetched by `LinkLive.linkLiveTest`.
-- These are fixed test inputs, not references to keep current: a URL here stands for its domain's framing policy,
-- so `gwsed` skips this file (`EXCLUDE_SEARCH_AND_REPLACE`); replacing one with eg. a local mirror would silently test nothing.
module Config.LinkLiveTestcases (badLinks, goodLinks) where

import qualified Data.Text as T (Text)

import DataFile (loadTSV)
import Utils (setLike)

import Config.LinkLive (byVerdict)

-- tested using `isURL` in `LinkLive` & are unique lists, with no overlap:
-- The URLs are in `LinkLiveTestcases.tsv`.
goodLinks, badLinks :: [T.Text]
goodLinks = setLike $ byVerdict ["good", "bad"] linkTable "good"
badLinks  = setLike $ byVerdict ["good", "bad"] linkTable "bad"
{-# NOINLINE goodLinks #-}
{-# NOINLINE badLinks #-}

linkTable :: [[T.Text]]
linkTable = loadTSV 2 "Config/LinkLiveTestcases.tsv"
{-# NOINLINE linkTable #-}
