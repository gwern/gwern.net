{-# LANGUAGE OverloadedStrings #-}
-- The source body has already passed through Hakyll's parsePage. Use the
-- same Markdown dialect as the page compiler, including generated IDs.
module EssaySource (parseBody, Anchor(..), anchorIndex) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Hakyll (defaultHakyllReaderOptions)
import Text.Pandoc (Block(..), Inline(..), Extension(Ext_smart), Pandoc, ReaderOptions(..), enableExtension, readMarkdown, runPure)
import Text.Pandoc.Walk (query)
import Utils (markdownExtensions)

parseBody :: T.Text -> Either String Pandoc
parseBody body = either (Left . show) Right (runPure $ readMarkdown options body)
  where options = defaultHakyllReaderOptions { readerExtensions = enableExtension Ext_smart markdownExtensions }

data Anchor = Heading | Container | Other | Ambiguous deriving (Eq, Show)

anchorIndex :: Pandoc -> M.Map T.Text Anchor
anchorIndex doc = M.fromListWith (\_ _ -> Ambiguous)
  [(k,v) | (k,v) <- query block doc ++ query inline doc, not (T.null k)]
  where
    block (Header _ (k,_,_) _) = [(k,Heading)]
    block (Div (k,_,_) _) = [(k,Container)]
    block (CodeBlock (k,_,_) _) = [(k,Other)]
    block (Table (k,_,_) _ _ _ _ _) = [(k,Other)]
    block (Figure (k,_,_) _ _) = [(k,Other)]
    block _ = []
    inline (Span (k,_,_) _) = [(k,Other)]
    inline (Link (k,_,_) _ _) = [(k,Other)]
    inline (Image (k,_,_) _ _) = [(k,Other)]
    inline (Code (k,_,_) _) = [(k,Other)]
    inline _ = []
