{-# LANGUAGE OverloadedStrings #-}

-- Run from static: ghc -ignore-dot-ghci -v0 -package random -Wall -Werror -ibuild build/test/TeXLogotypeTest.hs -e 'main'
module TeXLogotypeTest (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.Text as T (pack, unpack)

import Text.HTML.TagSoup (innerText, parseTags, Tag(TagOpen))

import Metadata.Format (cleanAbstractsHTML)
import Typography (typesetHtmlFieldPermanent)

main :: IO ()
main = do
  -- The c82 and LessWrong tooltip was broken by the old global " TeX" rewrite.
  let title = "‘Fancy Euclid’s Elements in TeX’, Slyusarev 2019"
      link = "<p><a href=\"https://habr.com/ru/articles/452520/\" title=\"" ++ title ++ "\">Sergey Slyusarev’s</a></p>"
      clean = T.unpack . typesetHtmlFieldPermanent True . cleanAbstractsHTML . T.pack
  check "cleanup preserves c82/LessWrong title" (attribute "a" "title" (cleanAbstractsHTMLS' link) == [title])
  check "full typography preserves native title text" (attribute "a" "title" (clean link) == [title])
  check "title did not become a logotype attribute" (not $ "data-logotype" `isInfixOf` clean link)

  let image = "<img src=\"/images/TeX-LaTeX.png\" alt=\"Use TeX and LaTeX here\" title=\"About LaTeX\">"
      output = clean image
  check "cleanup preserves image alt" (attribute "img" "alt" (cleanAbstractsHTMLS' image) == ["Use TeX and LaTeX here"])
  check "alt remains plain text" (attribute "img" "alt" output == ["Use TeX and LaTeX here"])
  check "image title remains plain text" (attribute "img" "title" output == ["About LaTeX"])
  check "image path unchanged" (attribute "img" "src" output == ["/images/TeX-LaTeX.png"])

  let prose = clean "<p>TeX, (LaTeX). <a href=\"https://example.org/\">TeX</a>; TeXbook LaTeXword.</p>"
  check "TeX and anchor label styled" (classCount "logotype-tex" prose == 2)
  check "LaTeX styled" (classCount "logotype-latex" prose == 1)
  check "punctuation and text retained" ("TeX, (LaTeX). TeX; TeXbook LaTeXword." `isInfixOf` innerText (parseTags prose))
  check "ordinary word prefixes unchanged" ("TeXbook LaTeXword." `isInfixOf` prose)
  check "idempotent typography" (clean prose == prose)

  let code = clean "<p><code>TeX LaTeX</code></p><pre><code>TeX LaTeX</code></pre>"
  check "inline and block code untouched" (classCount "logotype-tex" code == 0 && classCount "logotype-latex" code == 0)

  let formatted = "<p><span class=\"logotype-tex\">T<sub>e</sub>X</span> and <span class=\"logotype-latex\">L<span class=\"logotype-latex-a\">a</span>T<span class=\"logotype-latex-e\">e</span>X</span></p>"
  check "existing logos not nested" (classCount "logotype-tex" (clean formatted) == 1 && classCount "logotype-latex" (clean formatted) == 1)

check :: String -> Bool -> IO ()
check name ok = unless ok $ error ("TeX logotype regression: " ++ name)

attribute :: String -> String -> String -> [String]
attribute element key html = [value | TagOpen name attrs <- parseTags html,
                                     name == element, Just value <- [lookup key attrs]]

classCount :: String -> String -> Int
classCount cls html = length [() | TagOpen _ attrs <- parseTags html,
                                  Just classes <- [lookup "class" attrs], cls `elem` words classes]

-- the fixtures are `String`s:
cleanAbstractsHTMLS' :: String -> String
cleanAbstractsHTMLS' = T.unpack . cleanAbstractsHTML . T.pack
