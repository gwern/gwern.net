#! /usr/bin/env runghc
{-# OPTIONS_GHC -fno-warn-warnings-deprecations #-}
{-# LANGUAGE OverloadedStrings #-}
-- example usage: $ find ~/wiki/ -name "*.md" -exec runghc markdown-footnote-length {} \;
-- default: looks for footnotes >2400 characters long (too long on my screen)
import System.Environment (getArgs)
import Text.Pandoc (Extensions, disableExtension, Extension(Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists), bottomUpM, def, nullMeta, readMarkdown, pandocExtensions, writePlain,
                    readerExtensions, runPure, Inline(Note), Pandoc(..))
import Control.Monad (void, when)
import qualified Data.Text as T (append, length, pack, Text)
import qualified Data.Text.IO as TIO (readFile, putStrLn)

main :: IO ()
main = do (file:_) <- getArgs
          void (TIO.readFile file >>= processLint file)

processLint :: FilePath -> T.Text -> IO Pandoc
processLint f x = do let parsed = runPure $ readMarkdown def{readerExtensions=markdownExtensions} x
                     case parsed of
                      Right x' -> bottomUpM (footNoteCheck f) x'
                      Left _ -> error ("Could not parse: "++f)

footNoteCheck :: FilePath -> Inline -> IO Inline
footNoteCheck f x@(Note cntnts) = do let md = runPure $ writePlain def (Pandoc nullMeta cntnts)
                                     case md of
                                       Left _ -> return x
                                       Right md' -> do when (T.length md' > 2400) $ TIO.putStrLn (T.pack f `T.append` ": " `T.append` md') -- OK: a file name, for the message
                                                       return x
footNoteCheck _ x = return x

-- The site's Markdown dialect; keep in sync with `Utils.markdownExtensions` (this script is standalone).
markdownExtensions :: Extensions
markdownExtensions = foldr disableExtension pandocExtensions [Ext_grid_tables, Ext_line_blocks, Ext_example_lists, Ext_latex_macros, Ext_definition_lists]
