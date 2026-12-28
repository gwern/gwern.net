-- The source body has already passed through Hakyll's parsePage. Use the
-- same Markdown dialect as the page compiler, including generated IDs.
module EssaySource (anchorIndex, parseBody, Anchor(..)) where

import qualified Data.Map.Strict as M (fromListWith, Map)
import qualified Data.Text as T (null, Text)

import Hakyll (defaultHakyllReaderOptions)
import Text.Pandoc (enableExtension, readMarkdown, runPure, Block(CodeBlock, Div, Figure, Header, Table), Extension(Ext_smart),
                    Inline(Code, Image, Link, Span), Pandoc, ReaderOptions(readerExtensions))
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
