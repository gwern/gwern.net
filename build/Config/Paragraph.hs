module Config.Paragraph (minLength) where

import Numeric.Natural (Natural)

-- To exempt a single longer annotation, put `<!-- NOTE: lint override: paragraphs, REASON -->` in its abstract.
minLength :: Natural
minLength = 768
