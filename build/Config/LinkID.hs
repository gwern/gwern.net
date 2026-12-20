{-# LANGUAGE OverloadedStrings #-}
module Config.LinkID where

import qualified Data.Text as T (Text)

import Utils (setLike)

-- Explicit published aliases. A shared ID also requires matching DOIs.
-- Keep the existing local PDF as the destination of both references.
referenceMirrors :: [(T.Text, T.Text, T.Text)]
referenceMirrors =
  [ ("haushofer-salicath-2023", "/doc/iq/ses/2023-haushofer.pdf",
      "https://www.cambridge.org/core/journals/social-philosophy-and-policy/article/psychology-of-poverty-where-do-we-stand/0EE340EA852D6F3688C27F03024FA4DF")
  , ("lindqvist-et-al-2020", "/doc/psychology/2020-lindqvist.pdf",
      "https://academic.oup.com/restud/article/87/6/2703/5734654")
  ]

-- Published generated IDs predating the strict manual ID grammar.
-- Keep only these exact pairs, without relaxing validation of GTX input.
legacyReferences :: [(T.Text, T.Text)]
legacyReferences =
  [ ("gwern-doc-fiction-poetry-1963-valek-killingrabbits--:", "/doc/fiction/poetry/1963-valek-killingrabbits#:")
  , ("gwern-doc-math-humor-lion-hunting-abstract--history:", "/doc/math/humor/lion-hunting/abstract#history:")
  , ("gwern-lorem-block--block-elements:", "/lorem-block#block-elements:")
  , ("gwern-lorem-header--headers:", "/lorem-header#headers:")
  , ("gwern-lorem-link--internal-page-links:", "/lorem-link#internal-page-links:")
  , ("gwern-lorem-list--lists:", "/lorem-list#lists:")
  , ("_jgvg-2018", "https://news.ycombinator.com/item?id=17048329")
  , ("_delirium-2015", "https://news.ycombinator.com/item?id=9333611")
  , ("___mlm___-2019", "https://www.reddit.com/r/MachineLearning/comments/aq6jxf/p_stylegan_encoder_from_real_images_to_latent/")
  , ("__waitwut-2023", "https://www.reddit.com/r/afinil/comments/1701qka/modafinil_extraction_active_ingredient_extremely/")
  , ("_johnnyjones-2026", "https://x.com/_JohnnyJones/status/2097357027202777199")
  ]

-- Testing: unique list
affiliationAnchors :: [T.Text]
affiliationAnchors = setLike ["adobe", "ai21", "alephalpha", "alibaba", "allen", "amazon", "anthropic", "apollo", "apple", "arc", "autodesk"
                     , "baai", "baidu", "bair", "bilibili", "bloomberg", "borealis", "bytedance", "cerebras", "cohere", "conjecture"
                     , "databricks", "deepmind", "deepseek", "disney", "elementai", "eleutherai", "elicit", "epoch", "facebook"
                     , "flickr", "futurehouse", "github", "goodfire", "google", "google-graphcore", "googledeepmind", "graphcore"
                     , "huawei", "huggingface", "ibm", "inspur", "intel", "jd", "jetbrains", "kakao", "laion", "layer6ai", "lg"
                     , "lighton", "meituan", "microsoft", "microsoftnvidia", "minimax", "miri", "mistral", "moonshot", "naver"
                     , "netflix", "nnaisense", "nous", "novelai", "nvidia", "openai", "pangram", "pdf", "pinterest", "redwood"
                     , "sakana", "salesforce", "samsung", "sberbank", "scale", "schmidhuber", "sensetime", "snapchat", "sony"
                     , "spotify", "square", "stability", "stepfun", "tencent", "tensorfork", "twitter", "uber", "vivo", "yandex"
                     , "zhipu"]

-- Short citation names for organizational (or otherwise multi-word) authors, used by `LinkID.authorsToCite` in place of
-- the last word of the name: otherwise 'Blue Rose Research' cites as 'Research 2026' (& gets the ID 'research-2026',
-- which collides with every other '… Research'), & 'Pew Research Center' cites as 'Center 2007'.
-- Prefer an established abbreviation or nickname (as the organization or its readers use it: 'OSC', 'PGC-SCZ', 'SDNY', 'WaPo');
-- else the distinctive part ('Andon Labs' → 'Andon'); a short name with no better form may stay whole ('China Daily').
-- AI models credited as authors cite by model & version, without tier suffixes ('GPT-5.4 Pro' → 'GPT-5.4', 'Google Nano Banana Pro'
-- → 'Nano Banana'), as their last word is meaningless ('Pro') or a bare version number ('Nano Banana 2' → '2').
-- Keys must match the author as `authorsToCite` sees it: zero-width spaces included ('U.\8203S.'), & a parenthesized
-- acronym removed ('… (GWAS) Consortium' → '… Consortium'). Leave out people & pseudonyms which merely look like
-- organizations ('Ofir Press', 'Matt Post', 'The Cultural Tutor').
-- Keys are the exact (canonical) author name as it appears in the GTX author field; list 'The …' variants separately.
-- Changing an entry changes the generated ID of every annotation by that author: check that nothing links to the old ID.
-- Testing: unique keys; values start with a letter (periods are fine: `citeToID` drops them, 'GPT-5.4' → 'gpt-54')
authorCiteNames :: [(T.Text, T.Text)]
authorCiteNames = setLike
  [ ("ABC News", "ABC")
  , ("Adaptive Agent Team", "AdA")
  , ("The Agent Lightning Team", "Agent Lightning")
  , ("Agricultural Statistics Board", "ASB")
  , ("AI Digest", "AI Digest")
  , ("Airlines for America", "A4A")
  , ("Allen Institute For Artificial Intelligence", "AI2")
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
  , ("ChatGPT Images-2.0", "ChatGPT Images")
  , ("ChatGPT Images-2.5", "ChatGPT Images")
  , ("ChatGPT-4 o1-pro", "o1-pro")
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
  , ("European Medicines Agency", "EMA")
  , ("The Express Tribune", "Express Tribune")
  , ("Gemini Team", "Gemini")
  , ("The Genome of the Netherlands Consortium", "GoNL")
  , ("Global Biobank Meta-analysis Initiative", "GBMI")
  , ("Google Gemini", "Gemini")
  , ("Google Nano Banana Pro", "Nano Banana")
  , ("Google Threat Intelligence Group", "GTIG")
  , ("GPT-4 o1-pro", "o1-pro")
  , ("GPT-5 Pro", "GPT-5")
  , ("GPT-5 Sol", "GPT-5")
  , ("GPT-5.1 Pro", "GPT-5.1")
  , ("GPT-5.2 Pro", "GPT-5.2")
  , ("GPT-5.4 Pro", "GPT-5.4")
  , ("GPT-5.5 Pro", "GPT-5.5")
  , ("GPT-6 Astra", "GPT-6")
  , ("GPT-6.1 Sol", "GPT-6.1")
  , ("GPT-6.2 Astra", "GPT-6.2")
  , ("GPT-6.2 Sol", "GPT-6.2")
  , ("GPT-6.3 Astra", "GPT-6.3")
  , ("GPT-6.3 Sol", "GPT-6.3")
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
  , ("Kimi K2", "Kimi K2")
  , ("Kimi K2 Thinking", "Kimi K2")
  , ("Kimi K2.6 Thinking", "Kimi K2.6")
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
  , ("Microsoft Azure Quantum", "Azure Quantum")
  , ("Microsoft Research", "MSR")
  , ("Microsoft Research AI4Science", "AI4Science")
  , ("The Midas Project", "Midas Project")
  , ("The Midas Project Watchtower", "Midas Project")
  , ("Nano Banana 2", "Nano Banana 2")
  , ("Nano Banana 2.1", "Nano Banana 2.1")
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
  , ("OpenAI Developers", "OpenAI")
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
  -- Published before page locators retained the filename disambiguator.
  [ ("/doc/cs/algorithm/2019-hsu-3.pdf#page=33", "hsu-2019-page-33")
  , ("/doc/iq/2000-lubinski-2.pdf#page=24", "lubinski-2000-page-24")
  , ("/doc/statistics/bayes/2010-stigler-2.pdf#page=4", "stigler-2010-page-4")
  ]






