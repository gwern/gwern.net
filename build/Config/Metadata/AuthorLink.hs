{-# OPTIONS_GHC -O0 #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Author → biographical URL tables, used by `Metadata.Author` to hyperlink author names.
-- Split from `Config.Metadata.Author` (whose alias & cleanup tables `gwsed` must not touch) so that `gwsed` & `gwmv` keep these
-- references current: a renamed local file or a replaced dead homepage is rewritten here like any other link.
-- The 2 large tables are data files: `AuthorLink.tsv` (author, URL) & `AuthorLinkWikipedia.tsv` (authors with a Wikipedia article).
module Config.Metadata.AuthorLink (authorLink, authorLinkDB, authorWpLinkDB, authorWpMismatches, lessWrongSlugs) where

import Data.Map.Strict as M (fromList, Map)
import qualified Data.Text as T (Text)

import DataFile (loadTSV)
import Interwiki (toWikipediaEnURL)
import Utils (setLike)

-- Config tests: unique all, no loops, all values are URLs, no overlap between the non-canonical rewrites & the canonicals, no '&' present in key (usually means a corrupted HTML entity which should be replaced by a Unicode literal)
-- | LessWrong authors whose profile is not at their lowercased name (`Metadata.Author.authorProfile`). Only for LessWrong URLs, as names like "josh" are too common for `authorLink`.
lessWrongSlugs :: M.Map T.Text T.Text
lessWrongSlugs = M.fromList $ setLike
  [ ("ChristianWilliams", "christian-williams"), ("Emrik", "emrik-1"), ("KatSpartz", "ea247"), ("MathiasKB", "mathiaskirkbonde")
  , ("Natália", "natalia-mendonca"), ("Novalis", "novalis-1"), ("Quinn", "quinn-dougherty"), ("Richard_Ngo", "ricraz"), ("RobertM", "t3t")
  , ("SebastianG", "johnburidan"), ("alexei", "alexei-andreev"), ("aray", "alex-ray"), ("james.lucassen", "james-lucassen"), ("janus", "janus-1")
  , ("jefftk", "jkaufman"), ("josh", "josh-4"), ("p.b.", "p-b-1"), ("thedissonance.net", "thedissonance-net") ]

authorLinkDB :: M.Map T.Text T.Text
authorLinkDB = M.fromList authorLink
authorLink :: [(T.Text, T.Text)]
authorLink = zip authorWpLinkDB (map toWikipediaEnURL authorWpLinkDB) ++ -- the WP links come first, so that `authorLinkDB` lets an entry of `AuthorLink.tsv` override them
             map pair (setLike $ loadTSV 2 "Config/Metadata/AuthorLink.tsv")
  where pair [a, b] = (a, b)
        pair row    = error $ "Config.Metadata.AuthorLink.authorLink: impossible row: " ++ show row -- `loadTSV` checks the arity
{-# NOINLINE authorLink #-}

-- Skip only the automatic Wikipedia suggestion. Keep looking for other biographical links.
authorWpMismatches :: [T.Text]
authorWpMismatches = setLike
    -- The unqualified titles point to namesakes. Use the full names in the relevant bylines.
    [ "A. K. Bera", "Andrew Tang", "Sean Stevens"
    -- The papers are by researchers at NYU and BAAI. The Wikipedia articles cover chess players.
    , "Sagar Shah", "Zhao Xue"
    -- Use Ronald C. Kessler for the Harvard psychiatric epidemiologist.
    , "Ronald Kessler"
    -- The Wikipedia articles cover namesakes. The research bylines still need reliable profiles.
    , "Aditi Rao", "Ahmed Arif", "Anna Palmer", "Barbara Davis", "Bruce Berger"
    , "Chris Power", "Farhad Moshiri", "Ge Li", "Guy Fournier", "Hannah Kim"
    , "James Pinkerton", "Lisa Baird", "Marie Phillips", "May Chen", "Michael Moritz"
    , "Michelle Herman", "Peng Zhao", "Robin Young", "Samir Arora", "Sonya Williams"
    , "Thomas Warren", "Yun Wang"
    -- The Wikipedia biographies belong to namesakes. These credits still need confirmed profiles.
    , "Eric Nestler", "Harold M. Williams", "Hui Lei", "Kevin Stone", "Xiaoming Liu"
    , "Xinyu Zhang"
    -- The Wikipedia biographies are of athletes. The bylines belong to researchers or writers.
    , "Ajay Sharma", "Andrea Urrutia", "Chris Short", "Christina Kim", "Cliodhna O’Connor"
    , "Daniel Eriksson", "Emi Hasegawa", "Evan Armstrong", "Giang Nguyen", "Glenn Turner"
    , "Hannah Miller", "Jermaine Hall", "John Phan", "Jonathan Hartley", "Jørgen Møller"
    , "Kenji Kobayashi", "Kyle Gibson", "Louis Fox", "Masataka Sugimoto", "Masato Fukushima"
    , "Michael A. Taylor", "Minh Nguyen", "Neil Robertson", "Nicholas Trainor", "Nobuyuki Sato"
    , "Samantha Watson", "Sergey Melnikov", "Takashi Abe", "Takuro Yamashita", "Tom Chadwick"
    , "Yu Yamamoto"
    -- The Wikipedia biographies predate the researchers and journalists in the annotations.
    , "Agus Salim", "Alexey Kurakin", "Antonio Cano", "Asa Fitch", "Charles Beattie"
    , "Daniel Watson", "Daniel Ziegler", "David Dale", "David Rein", "Dwight Dickinson"
    , "Finn Rasmussen", "George B. Grant", "Jacob Wallace", "James Cook", "James G. Wilson"
    , "James H. Cartwright", "Jean Maillard", "Jerome Connor", "John Burden", "John Harrison"
    , "John Ledyard", "John M. Shelton", "John Marshall", "John R. White", "Josef Priller"
    , "Joseph F. Quinn", "Joseph Schmidt", "Julian Roth", "Louis Faury", "Lucy Harrison"
    , "Michael Moutoussis", "R. M. Murray", "Richard Everett", "Robert C. Thompson", "Samuel L. Smith"
    , "Tan Yu", "William Turton", "Yi Jiang", "Zachary Fisher"
    -- Wikipedia matches in public office, the arts or law instead of the relevant scholarly and journalistic work.
    , "Andrew Sparkes", "Daniel J. Carroll", "Derek Pang", "Eric Chu", "Eric Hill"
    , "Fang Liu", "Gary Greenberg", "Greg Gorman", "Hiroyuki Morita", "Jagmeet Singh"
    , "James Alexander Hamilton", "James Cross", "Jason Downer", "John Dean", "John O’Mahony"
    , "Jon Porter", "Laura Crane", "Laura Kelly", "Mark Neumann", "Philip Mansfield"
    , "Robert Maier", "Sean Mayes", "Simon Tong"
    -- Historical and occupational namesakes of the study authors.
    , "A. L. Barker", "Akhilesh Jaiswal", "Alain Pellet", "Alan Sullivan", "Alec Smith"
    , "Alejandro Pardo", "Alexander Hart", "Alexander Roberts", "Amy Price", "Ana Miranda"
    , "Andreas Brandstätter", "Andrew Berg", "Andrew Jackson", "Andrew Keller", "Andy Cox"
    , "Arne Skaug", "Arun Kumar Gupta", "Ashish Khetan", "Audrey Smith"
    , "Benjamin McMahon", "Bo Yang", "Brian Williams", "Bruce M. Cohen", "Catherine Marshall"
    , "Charles Curtis", "Charles Dickens", "Charles P. Davis", "Christian Schneider", "Christian Wirth"
    , "Christopher Koch", "Claude Gaillard", "Colleen Lawless", "Craig Ross", "Dan Liu"
    , "Daniel Hoffman", "Daniel Marcus", "Daniel O’Connell", "David Amar", "David Cameron"
    , "David Cuthbertson", "David Harker", "David Lau", "David M. Lawson", "David Ong"
    , "David Richter", "David Saxon", "David Whitney", "Denis Davydov", "Dennis Kim"
    , "Douglas Fraser", "Eileen Roberts", "Elizabeth Dunne", "Elizabeth Gaskell", "Ella Fitzgerald"
    , "Emily Mitchell", "Emily Weiss", "Eric Williams", "Erik Lindgren", "Evan Maxwell"
    , "Fan Wu", "Fernando Díaz", "Franco Lucchini", "Franz König"
    , "Fritz Cremer", "George Heald", "Gudrun Wagner", "Hannah Robinson", "Hao Zhou"
    , "Harold Schneider", "Helgi Jonsson", "Helmut Schäfer", "Henri Chabrol", "Ian Watt"
    , "Ingvar Andersson", "J. M. Robson", "James A. King", "James H. Stark", "James J. Murphy"
    , "James M. Davis", "James McCracken", "Jan van der Laan", "Jason Liang", "Javier de la Rosa"
    , "Jeffrey Jensen", "Jess Smith", "Jingjing Wang", "Joe Boyd"
    , "John Fang", "John Kemp", "John R. Kramer", "John R. Thompson", "Jonathan Browne"
    , "Jordan Anderson", "Jordi Torres", "Joseph M. Baker", "Justin Chang"
    , "Kevin Holden", "Kim Rose", "Krishnan Srinivasan", "Larry Rudolph", "Lars Gustafsson"
    , "Laura Morelli", "Lawrence S. Phillips", "Leslie Fritz"
    , "Linda Goodman", "Logan Wright", "Louise Fraser", "Lu Sheng", "Lu Xun"
    , "Ludovic Auger", "Luke Bates", "Mark A. Davis", "Mark Aldrich", "Mark S. Allen"
    , "Martin Hinton", "Martin Lucas", "Max Pfeiffer", "Mette Thomsen", "Miao Hua"
    , "Michael Crossley", "Michael Rosenblum", "Mikhail Sablin", "Mohammad Azam Khan", "Nicholas Evans"
    , "Nicholas Graham", "Nils Henriksson", "Nina Singh", "Nolan Miller", "Olav Dalgard"
    , "Omar Agha", "Patricio Saavedra", "Paul R. Jones", "Pauline Smith", "Peter Craig"
    , "Peter Straub", "Ramon Reyes", "Richard J. Shaw", "Richard Sandford"
    , "Richard W. Grant", "Robert Baldwin", "Robert C. Barber", "Robert Frank", "Robert Meier"
    , "Robert W. Brooks", "Robert Wishart", "Russell Coleman", "Sahib Singh", "Sana Amanat"
    , "Sarah Henderson", "Sergey Markov", "Sergio Guadarrama", "Steven Reich", "Susan Anderson"
    , "Thomas Braun", "Thomas E. Moore", "Thomas Paine", "Tim Byrne", "Toby Johnson"
    , "Tony Lee", "Uwe Scholz", "William Foran", "William L. Holland"
    , "Xi Wang", "Yi Ji", "Yoshio Miki", "Yu Song", "Yuan Jiang"
    , "Yuan Liang", "Yuan Xie", "Yue Wan", "Yves Bertrand", "Zhou Ren"
    , "Zong Chen"
    ]

-- Config tests: none, tested via `authorLinkDB` as a whole
authorWpLinkDB :: [T.Text]
authorWpLinkDB = setLike $ concat $ loadTSV 1 "Config/Metadata/AuthorLinkWikipedia.tsv"
{-# NOINLINE authorWpLinkDB #-}
