module FigureCaptionClosureTest (main) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import qualified Data.Text as T (pack, unpack)
import System.Directory (doesFileExist)

import qualified Metadata.HTMLStructure as H (closeFigureCaptions)
import Typography (typesetHtmlFieldPermanent)

-- the fixtures are `String`s (read with `readFile`); the function under test is `Text`:
closeFigureCaptions :: String -> String
closeFigureCaptions = T.unpack . H.closeFigureCaptions . T.pack

assert :: String -> Bool -> IO ()
assert label result = unless result $ error ("FigureCaptionClosureTest: " ++ label)

fixture :: String -> IO String
fixture name = findFile ["build/test/fixtures/figure-caption-closure/", "test/fixtures/figure-caption-closure/",
                         "static/build/test/fixtures/figure-caption-closure/"]
  where
    findFile [] = error ("Cannot locate figure caption closure fixture " ++ name)
    findFile (directory : rest) = do
      exists <- doesFileExist (directory ++ name)
      if exists then readFile (directory ++ name) else findFile rest

main :: IO ()
main = do
  let figure = "<figure><img src=\"/image.png\" alt=\"Image\"><figcaption>Caption.</figure>"
      fixed = "<figure><img src=\"/image.png\" alt=\"Image\"><figcaption>Caption.</figcaption></figure>"
      positives =
        [ (figure, fixed)
        , ("\t\r\n" ++ figure, "\t\r\n" ++ fixed)
        , ("\t<FIGURE><FIGCAPTION>é &amp; Ω\r\n</FIGURE>", "\t<FIGURE><FIGCAPTION>é &amp; Ω\r\n</figcaption></FIGURE>")
        , ("<div>" ++ figure ++ figure ++ "</div>", "<div>" ++ fixed ++ fixed ++ "</div>")
        ]
      unchanged =
        [ fixed
        , "<figure><figcaption><em>Caption.</figure>"
        , "<figure><figcaption><p>Caption.</figure>"
        , "<figure><div><figcaption>Caption.</figure></div>"
        , "<figure><figcaption>Caption.</figure></figcaption>"
        , "<figure><figcaption>Caption."
        , "<figure><figcaption>Outer." ++ figure ++ "</figcaption></figure>"
        , "<pre>" ++ figure ++ "</pre>"
        , "<code>" ++ figure ++ "</code>"
        , "<script>const sample = '" ++ figure ++ "';</script>"
        , "<style>/* " ++ figure ++ " */</style>"
        , "<textarea>" ++ figure ++ "</textarea>"
        , "<template>" ++ figure ++ "</template>"
        , "<svg>" ++ figure ++ "</svg>"
        , "<math>" ++ figure ++ "</math>"
        , "<!-- " ++ figure ++ " -->"
        , "<img src=\"/image.png\" alt='<figure><figcaption>Caption.</figure>'>"
        , "&lt;figure&gt;&lt;figcaption&gt;Caption.&lt;/figure&gt;"
        , "<figure/><figcaption>Caption.</figure>"
        , "</div>" ++ figure
        , figure ++ "<span>unfinished"
        ]
  forM_ positives $ \(input, expected) -> do
    assert "only the missing caption closer is inserted" (closeFigureCaptions input == expected)
    assert "repair is idempotent" (closeFigureCaptions expected == expected)
  forM_ unchanged $ \input ->
    assert ("ambiguous or already valid HTML stays unchanged: " ++ input)
      (closeFigureCaptions input == input)

  -- These complete GTX bodies cover both originally reported captions and
  -- every matching direct-child case in the December 7 corpus scan.
  forM_ ["previous-07", "previous-17", "current-01", "current-02", "current-03", "current-04", "current-05"] $ \name -> do
    input <- fixture (name ++ ".html")
    expected <- fixture (name ++ ".expected.html")
    assert (name ++ ": exact source-preserving repair") (closeFigureCaptions input == expected)
    assert (name ++ ": idempotent") (closeFigureCaptions expected == expected)
    assert (name ++ ": production typesetting repairs before parsing")
      (typeset input == typeset expected)

  let rendered = typeset (figure ++ "<p>Following paragraph.</p>")
  assert "production caption closes before following content"
    ("</figcaption>\n</figure>\n<p>Following paragraph.</p>" `isInfixOf` rendered)

-- the fixtures are `String`s:
typeset :: String -> String
typeset = T.unpack . typesetHtmlFieldPermanent True . T.pack
