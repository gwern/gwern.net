{-# LANGUAGE OverloadedStrings #-}
-- | `Metadata.DOI`: known URL/DOI pairs; URLs which must give nothing; and properties, over every known pair & generated IDs.
module DOITest (main) where

import Control.Monad (forM_, unless)
import Data.Either (isRight)
import Data.Maybe (isJust)
import qualified Data.Text as T (drop, inits, length, null, pack, replace, take, unpack, Text)

import LinkMetadataTypes (MetadataItem)
import Metadata.DOI (addURLDOI, doiFromURL)
import qualified Metadata.Misc as Misc (entry)
import Path (toPath)

equal :: (Eq a, Show a) => T.Text -> a -> a -> IO ()
equal label expected actual = unless (expected == actual) $ error ("FAIL: " ++ T.unpack label ++ ": expected " ++ show expected ++ ", got " ++ show actual)

-- Real pairs, whose DOIs were checked with the registries.
known :: [(T.Text, T.Text)]
known =
  [ -- the DOI is in the URL:
    ("https://dl.acm.org/doi/pdf/10.1145/1822258.1822279", "10.1145/1822258.1822279")
  , ("https://doi.org/10.1038/83993", "10.1038/83993")
  , ("https://www.cochranelibrary.com/doi/10.1002/14651858.CD002966.pub3/epdf/standard", "10.1002/14651858.CD002966.pub3")
  , ("https://www.frontiersin.org/articles/10.3389/fpsyg.2024.1309142/full", "10.3389/fpsyg.2024.1309142")
  , ("https://www.biorxiv.org/content/10.1101/2021.02.25.432891.full", "10.1101/2021.02.25.432891")
  , ("https://www.biorxiv.org/content/10.1101/2021.02.25.432891v2.full", "10.1101/2021.02.25.432891")
  , ("https://nutritionj.biomedcentral.com/counter/pdf/10.1186/1475-2891-11-56.pdf", "10.1186/1475-2891-11-56")
  , ("https://link.springer.com/article/10.1007/BF00992699", "10.1007/BF00992699")
  , ("https://academic.oup.com/cercor/advance-article/doi/10.1093/cercor/bhx268/4560155", "10.1093/cercor/bhx268")
  , ("https://libgen.li/scimag/10.1080%2F1042771032000147498", "10.1080/1042771032000147498")
  , ("https://dataverse.harvard.edu/dataset.xhtml?persistentId=doi:10.7910/DVN/OGVWDE", "10.7910/DVN/OGVWDE")
  , ("https://journals.plos.org/plosone/article?id=10.1371/journal.pone.0000217", "10.1371/journal.pone.0000217")
    -- the DOI is made from the ID in the URL:
  , ("https://arxiv.org/abs/2106.01345", "10.48550/arXiv.2106.01345")
  , ("https://www.nber.org/papers/w19136", "10.3386/w19136")
  , ("https://elifesciences.org/articles/20899", "10.7554/eLife.20899")
  , ("https://zenodo.org/records/10035659", "10.5281/zenodo.10035659")
  , ("https://osf.io/preprints/psyarxiv/jsz58_v6", "10.31234/osf.io/jsz58_v6")
  , ("https://osf.io/preprints/socarxiv/ajz2q/", "10.31235/osf.io/ajz2q")
  , ("https://www.nature.com/articles/ejhg2017105", "10.1038/ejhg.2017.105")
  , ("https://www.nature.com/articles/s41599-019-0366-y", "10.1057/s41599-019-0366-y")
  , ("https://www.nature.com/articles/hdy19514.pdf", "10.1038/hdy.1951.4")
  , ("https://www.nature.com/articles/mp20152", "10.1038/mp.2015.2")
  ]

unknown :: [T.Text]
unknown =
  [ "", "https://", "https://doi.org/", "https://doi.org/10.1038", "https://doi.org/10.1038/", "/doc/iq/2004-warren.pdf", "10.1038/83993"
  , "https://dl.acm.org/doi/10.5555/3295222.3295349" -- ACM's placeholder for items without a DOI
  , "https://www.science.org/doi/10.1126/blog-post.14882" -- likewise unregistered
  , "https://journals.plos.org/plosbiology/article/info%3Adoi%2F10.1371%2Fj" -- truncated
    -- supplements are not the paper:
  , "https://journals.sagepub.com/doi/suppl/10.1177/0956797619849435/suppl_file/Gladstone_Supplemental_Material_rev.pdf#page=12"
  , "https://static-content.springer.com/esm/art%3A10.1038%2Fmp.2014.188/MediaObjects/41380_2015_BFmp2014188_MOESM469_ESM.pdf"
    -- numbers which only look like one:
  , "https://example.com/10.4/release-notes", "https://example.com/v10.1234/foo", "https://example.com/?q=10.1038/83993"
    -- the ID needs a lookup:
  , "https://pmc.ncbi.nlm.nih.gov/articles/PMC1781280/", "https://www.sciencedirect.com/science/article/pii/S0002929707638841"
  , "https://www.nature.com/articles/4800840" -- '10.1038/sj.bdj.4800840'
  , "https://papers.ssrn.com/sol3/papers.cfm?abstract_id=4166388" -- SSRN registers only some papers: '10.2139/ssrn.4166388' does not exist
    -- not a paper's page:
  , "https://www.nber.org/papers", "https://zenodo.org/communities/foo", "https://osf.io/r3c8f/overview", "https://www.nature.com/articles/"
  ]

item :: [(T.Text,T.Text)] -> MetadataItem
item kvs = ("Title", "Author", "2020", "2021-01-01", kvs, ["tag"], "<p>Abstract.</p>")

main :: IO ()
main = do
  forM_ known   $ \(url,doi) -> equal url (Just doi) (doiFromURL url)
  forM_ unknown $ \url       -> equal url Nothing    (doiFromURL url)

  -- Properties. 1. Neither the scheme nor a fragment (such as our '#org=…' affiliations) changes the DOI:
  forM_ known $ \(url,doi) -> forM_ ["#deepmind", "#page=2", "#org=openai&page=3"] $ \fragment -> do
    equal ("fragment of " <> url) (Just doi) (doiFromURL (url <> fragment))
    equal ("HTTP " <> url) (Just doi) (doiFromURL (T.replace "https://" "http://" url))

  -- 2. Every known DOI is read back from its resolver URL, however that is escaped, & from any publisher's view of the page:
  forM_ known $ \(_,doi) -> do
    equal ("resolver of " <> doi) (Just doi) (doiFromURL ("https://doi.org/" <> doi))
    equal ("escaped resolver of " <> doi) (Just doi) (doiFromURL ("https://doi.org/" <> T.replace "/" "%2F" doi))
    forM_ ["", "/", "/full", "/abstract", "/pdf", "/epdf/standard", ".full", ".full.pdf", ".pdf", "?download=true", "/full?utm=1#s2"] $ \view ->
      equal (doi <> " as " <> view) (Just doi) (doiFromURL ("https://www.example.com/doi/" <> doi <> view))

  -- 3. Total, & whatever it returns is a DOI which `GTX` can store: tried on every prefix of every URL, & with every character of each replaced.
  let mangled = concat [ T.inits url ++ [ T.take n url <> c <> T.drop (n+1) url | n <- [0 .. T.length url - 1], c <- ["/","%","?","#"," ","é","\"","10."] ]
                       | url <- map fst known ++ unknown ]
  forM_ mangled $ \url -> forM_ (doiFromURL url) $ \doi ->
    unless (isRight (Misc.entry "doi" doi)) $ error ("FAIL: unstorable DOI " ++ show doi ++ " from " ++ show url)

  -- 4. Different IDs have different DOIs, each of which ends in its ID:
  forM_ [("https://www.nber.org/papers/w","10.3386/w"), ("https://elifesciences.org/articles/","10.7554/eLife."), ("https://zenodo.org/records/","10.5281/zenodo.")] $ \(site,prefix) ->
    forM_ (takeWhile (< 10^(9::Int)) (iterate (\n -> n * 7 + 3) (1::Int))) $ \n ->
      let serial = T.pack (show n) in equal (site <> serial) (Just (prefix <> serial)) (doiFromURL (site <> serial))

  -- 5. `addURLDOI` only ever adds a DOI: never over an existing one (eg. of the journal version), & doing it twice changes nothing.
  forM_ (filter (not . T.null) (map fst known ++ unknown)) $ \url -> do
    let journal = item [("doi","10.1000/journal"), ("id","smith-2020")]
        other   = item [("id","smith-2020")]
        added   = addURLDOI (toPath url) other
    equal ("existing DOI of " <> url) journal (addURLDOI (toPath url) journal)
    equal ("twice " <> url) added (addURLDOI (toPath url) added)
    equal ("the rest of " <> url) (item (maybe [] (\doi -> [("doi",doi)]) (doiFromURL url) ++ [("id","smith-2020")])) added
  unless (all (isJust . doiFromURL . fst) known) $ error "FAIL: known URL without a DOI"
