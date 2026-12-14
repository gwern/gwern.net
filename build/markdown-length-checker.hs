#! /usr/bin/env runghc
{-# LANGUAGE OverloadedStrings #-}
-- example usage: $ find ~/wiki/ -name "*.md" -exec runghc markdown-length-checker.hs {} \;
--
-- default: looks for lines >110 characters long inside codeblocks, which suggests source code that
-- needs to be rewritten for more clarity.
import System.Environment (getArgs)
import Text.Pandoc (Extensions, disableExtension, Extension(Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists), def, readMarkdown, runPure, pandocExtensions, queryWith, readerExtensions, topDown, Block(CodeBlock, Plain), Pandoc)
import qualified Data.Text as T (append, empty, length, lines, pack, unlines, Text)
import Data.Text.IO as TIO (readFile, putStr)

main :: IO ()
main = do (file:_) <- getArgs
          f <- TIO.readFile file
          let results = processLint file f
          TIO.putStr results

processLint :: FilePath -> T.Text -> T.Text
processLint f x = do let parsed = runPure $ readMarkdown def{readerExtensions=markdownExtensions} x
                     case parsed of
                      Right x' -> let matches = lineCheck x' in
                        if not (null matches) then T.pack $ unlines $ map (\b -> f++": " ++ show b) matches else T.empty -- OK: file name & `show`n blocks, for the report
                      Left err -> "Could not parse: " `T.append` T.pack f `T.append` T.pack (show err) -- OK: a file name & `show`n error, for the message

lineCheck :: Pandoc -> [Block]
lineCheck = queryWith clean . topDown longCodeLines

clean :: Block -> [Block]
clean x@(CodeBlock _ _) = [x]
clean _ = []

longCodeLines :: Block -> Block
longCodeLines x@(CodeBlock _ cntnt) = let tooLong = T.unlines $ filter (\t -> T.length t >= 110) $ T.lines cntnt
                                               in if T.length tooLong == 0 then Plain [] else x
longCodeLines _ = Plain []

-- The site's Markdown dialect; keep in sync with `Utils.markdownExtensions` (this script is standalone).
markdownExtensions :: Extensions
markdownExtensions = foldr disableExtension pandocExtensions [Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists]
