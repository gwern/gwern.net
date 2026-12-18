{-# LANGUAGE OverloadedStrings #-}
module Config.LinkID where

import qualified Data.Text as T (Text)

import Utils (setLike)

-- Testing: unique list
affiliationAnchors :: [T.Text]
affiliationAnchors = setLike ["ai21", "adobe", "alibaba", "allen", "amazon", "anthropic", "apple", "baai", "baidu", "bair", "bytedance"
                     , "cerebras", "cohere", "deepmind", "deepseek", "eleutherai", "elementai", "facebook", "flickr", "github", "google"
                     , "google-graphcore", "googledeepmind", "graphcore", "huawei", "huggingface", "ibm", "intel", "jd", "kakao"
                     , "laion", "lighton", "microsoft", "microsoftnvidia", "miri", "moonshot", "naver", "nvidia", "openai", "pinterest", "pdf"
                     , "salesforce", "samsung", "sberbank", "schmidhuber", "sensetime", "snapchat", "sony", "spotify", "tencent"
                     , "tensorfork", "twitter", "uber", "yandex"]

-- Short citation names for organizational (or otherwise multi-word) authors, used by `LinkID.authorsToCite` in place of
-- the last word of the name: otherwise 'Blue Rose Research' cites as 'Research 2026' (& gets the ID 'research-2026',
-- which collides with every other '… Research'), & 'Pew Research Center' cites as 'Center 2007'.
-- Prefer an established abbreviation or nickname (as the organization or its readers use it: 'OSC', 'PGC-SCZ', 'SDNY', 'WaPo');
-- else the distinctive part ('Andon Labs' → 'Andon'); a short name with no better form may stay whole ('China Daily').
-- Keys must match the author as `authorsToCite` sees it: zero-width spaces included ('U.\8203S.'), & a parenthesized
-- acronym removed ('… (GWAS) Consortium' → '… Consortium'). Leave out people & pseudonyms which merely look like
-- organizations ('Ofir Press', 'Matt Post', 'The Cultural Tutor').
-- Keys are the exact (canonical) author name as it appears in the GTX author field; list 'The …' variants separately.
-- Changing an entry changes the generated ID of every annotation by that author: check that nothing links to the old ID.
-- Testing: unique keys; values start with a letter & have no periods
authorCiteNames :: [(T.Text, T.Text)]
authorCiteNames = setLike
  [ ("ABC News", "ABC")
  , ("Adaptive Agent Team", "AdA")
  , ("The Agent Lightning Team", "Agent Lightning")
  , ("Agricultural Statistics Board", "ASB")
  , ("AI Digest", "AI Digest")
  , ("Airlines for America", "A4A")
  , ("American Academy of Pediatrics Ohio Chapter", "AAP Ohio")
  , ("American Governance Foundation Inc", "AGF")
  , ("American Medical Association", "AMA")
  , ("American Philosophical Society Library", "APS Library")
  , ("American Physiological Society", "APS")
  , ("American Psychological Association", "APA")
  , ("American Veterinary Medical Association", "AVMA")
  , ("Andon Labs", "Andon")
  , ("Anthropic Frontier Red Team", "Anthropic Red Team")
  , ("Apollo Research", "Apollo")
  , ("Arnell Group", "Arnell")
  , ("Associate Parliamentary Group for Animal Welfare", "APGAW")
  , ("Associated Press", "AP")
  , ("The Associated Press", "AP")
  , ("Association for Computational Heresy", "ACH")
  , ("The Association for Pet Obesity Prevention", "APOP")
  , ("Biohackinfo News", "Biohackinfo")
  , ("BIOS Consortium", "BIOS")
  , ("Blue Rose Research", "BRR")
  , ("The Brainstorm Consortium", "Brainstorm")
  , ("British Medical Journal", "BMJ")
  , ("The British Psychological Society", "BPS")
  , ("Broadridge Financial Solutions Inc", "Broadridge")
  , ("Bulletin of the Atomic Scientists", "BAS")
  , ("Cat Health Network", "Cat Health")
  , ("Catholic News Service", "CNS")
  , ("Cell Press", "Cell")
  , ("Central Committee of the Communist Party of China", "CCP")
  , ("Chameleon Team", "Chameleon")
  , ("China Daily", "China Daily")
  , ("Coalition for Evidence-Based Policy", "CEBP")
  , ("Computational Stylistics Group", "CSG")
  , ("Creative Commons", "CC")
  , ("Cross-Disorder Group of the Psychiatric Genomics Consortium", "PGC-CDG")
  , ("The Daily Telegraph", "Telegraph")
  , ("DCCT Research Group", "DCCT")
  , ("DeepSpeed Team", "DeepSpeed")
  , ("Derbyshire Record Office", "Derbyshire")
  , ("the DIAbetes Genetics Replication And Meta-analysis Consortium", "DIAGRAM")
  , ("The Dice Lab", "Dice Lab")
  , ("The Editors of The Lancet", "Lancet")
  , ("Entomology Today", "Entomology Today")
  , ("Epoch AI", "Epoch")
  , ("Equestria Daily", "EqD")
  , ("Esolang Wiki", "Esolang")
  , ("Estonian Biobank Research Team", "EstBB")
  , ("The Express Tribune", "Express Tribune")
  , ("Gemini Team", "Gemini")
  , ("The Genome of the Netherlands Consortium", "GoNL")
  , ("Global Biobank Meta-analysis Initiative", "GBMI")
  , ("Google Threat Intelligence Group", "GTIG")
  , ("Hacker News", "HN")
  , ("The Harris Poll", "Harris Poll")
  , ("Holara AI", "Holara")
  , ("Inception Labs", "Inception")
  , ("Inflection AI", "Inflection")
  , ("Institute for Policy Research", "IPR")
  , ("International Association of Physicians in AIDS Care", "IAPAC")
  , ("The International Schizophrenia Consortium", "ISC")
  , ("Internet Archive", "IA")
  , ("The Journal of Social Psychology editors", "JSP")
  , ("Kennedy Space Center", "KSC")
  , ("Kimi Team", "Kimi")
  , ("League of Entropy", "League of Entropy")
  , ("Levelt Committee", "Levelt")
  , ("Long Now Foundation", "Long Now")
  , ("Los Alamos Study Group", "LASG")
  , ("Mainichi Times", "Mainichi")
  , ("Major Depressive Disorder Working Group of the Psychiatric Genomics Consortium", "PGC-MDD")
  , ("Mammalian Methylation Consortium", "MMC")
  , ("Mathematical Association of America", "MAA")
  , ("The mathlib Community", "mathlib")
  , ("Meta Fundamental A\8203I Research Diplomacy Team", "FAIR")
  , ("The Metropolitan Opera", "Met Opera")
  , ("Microsoft Research", "MSR")
  , ("The Midas Project", "Midas Project")
  , ("The Midas Project Watchtower", "Midas Project")
  , ("National Academies of Sciences", "NASEM")
  , ("National Crime Agency", "NCA")
  , ("National Research Council", "NRC")
  , ("New York Times", "NYT")
  , ("The New York Times", "NYT")
  , ("Nomic AI", "Nomic")
  , ("Noort Committee", "Noort")
  , ("The Nucleic Acid Observatory Consortium", "NAO")
  , ("NVIDIA ADLR", "NVIDIA")
  , ("The Onion", "Onion")
  , ("Open Ended Learning Team", "OEL")
  , ("Open Science Collaboration", "OSC")
  , ("Palisade Research", "Palisade")
  , ("Panel on Nuclear Weapons Safety of the House Armed Services Committee", "Drell Panel")
  , ("Penn State University", "Penn State")
  , ("Pew Research Center", "Pew")
  , ("Pony Preservation Project", "PPP")
  , ("Prince Market Research", "Prince")
  , ("Progress Studies for Young Scholars", "PSYS")
  , ("Psychonaut Wiki", "PsychonautWiki")
  , ("The Public Domain Review", "PDR")
  , ("RECORD Trial Group", "RECORD")
  , ("Regional Court of Munich", "Munich Court")
  , ("Ronin Network", "Ronin")
  , ("The Royal Swedish Academy of Sciences", "RSAS")
  , ("The Schizophrenia Psychiatric Genome-Wide Association Study Consortium", "PGC-SCZ")
  , ("Schizophrenia Working Group of the Psychiatric Genomics Consortium", "PGC-SCZ")
  , ("Science Corporation", "Science Corp")
  , ("Semiconductor Industry Association", "SIA")
  , ("Sizigi Studios", "Sizigi")
  , ("Southern District of New York", "SDNY")
  , ("The SPRINT Research Group", "SPRINT")
  , ("State of Texas", "Texas")
  , ("State of Utah", "Utah")
  , ("Sulzer Regional Library", "Sulzer Library")
  , ("Surge AI", "Surge")
  , ("Thinking Machines Inc", "Thinking Machines")
  , ("U.\8203S. Department of Justice", "DOJ")
  , ("UCL DICE", "DICE")
  , ("The U\8203K Biobank Whole-Genome Sequencing Consortium", "UKB WGS")
  , ("Unicode Consortium", "Unicode")
  , ("United States District Court for the Eastern District of Pennsylvania", "EDPA")
  , ("United States District Court Southern District of New York", "SDNY")
  , ("University of Alberta Evidence-based Practice Center", "UAEPC")
  , ("Unlimited Dream Co.", "Unlimited Dream")
  , ("US Department of Commerce", "Commerce")
  , ("US Department of Justice", "DOJ")
  , ("UWA International Law Society", "UWA ILS")
  , ("Washington Post", "WaPo")
  , ("Western District of Pennsylvania", "WDPA")
  , ("Wiz Research", "Wiz")
  , ("World Bank Group", "World Bank")
  , ("Yonhap News Agency", "Yonhap")
  ]

-- Testing: unique keys & unique values; keys are URIs, values are not URIs (to guard against swaps) & start with letters with no periods
linkIDOverrides :: [(T.Text, T.Text)]
linkIDOverrides = setLike
  [
  ]






