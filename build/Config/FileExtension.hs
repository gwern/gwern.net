{-# LANGUAGE OverloadedStrings #-}
{- Config.FileExtension: the file extensions which may appear in a local path, by kind; their union is the whitelist.

A local path's last component either has one of these extensions (it is a file) or has none (it is an essay): anything else
is an error, not a guess (#26). So a dot elsewhere ('/gpt-3#section-1.5', '/doc/personal/2011-gwern-yourmorals.org/index')
is never mistaken for an extension, and a new kind of file must be added here (and given an icon in `Config.LinkIcon`,
which `Test` checks) before it can be linked.

Each kind is 1 list, used by the code which cares about that kind (`Image`, `Annotation.Video`, `LinkMetadataTypes`…) instead
of a private copy. All are spelled with their dot, in the case used on disk (lower-case, but for R's '.R'), and are
polymorphic so that 1 list serves both links (`Text`) & file names (`FilePath`). No imports: any module may use this one. -}
module Config.FileExtension (fileExtensions, htmlSubstituteExtensions, imageExtensions, imageURLExtensions, mediaExtensions, videoExtensions) where

import Data.String (IsString)

-- | Every extension a local file may have: the union of the kinds below. (Test: unique; every one has a link-icon.)
fileExtensions :: IsString a => [a]
fileExtensions = concat [ imageURLExtensions, imageSourceExtensions, mediaExtensions, subtitleExtensions
                        , documentExtensions, htmlSubstituteExtensions, dataExtensions, webExtensions, codeExtensions
                        , archiveExtensions, fontExtensions ]

-- * Images

-- | Images which the site displays (as `<img>`, with dimensions, thumbnails, inversion etc.).
imageExtensions :: IsString a => [a]
imageExtensions = [".bmp", ".gif", ".ico", ".jpg", ".png", ".svg", ".xcf"]

-- | Image formats & spellings which are not used for the site's own files, but are images when a URL has them.
imageForeignExtensions :: IsString a => [a]
imageForeignExtensions = [".avif", ".jpeg", ".tif", ".tiff", ".webp"]

-- | Is this URL (local or not) an image? For dark-mode inversion, thumbnails & the metadata editor's image keys.
imageURLExtensions :: IsString a => [a]
imageURLExtensions = imageExtensions ++ imageForeignExtensions

-- | Editable originals, linked as downloads & never displayed.
imageSourceExtensions :: IsString a => [a]
imageSourceExtensions = [".psd"]

-- * Audio & video

-- | Video which the site displays (as `<video>`).
videoExtensions :: IsString a => [a]
videoExtensions = [".mp4", ".webm", ".avi"]

-- | Other video containers: tags can be read from them, but they are linked, not displayed.
videoContainerExtensions :: IsString a => [a]
videoContainerExtensions = [".mkv", ".mov", ".m4v"]

audioExtensions :: IsString a => [a]
audioExtensions = [".mp3", ".m4a", ".wav", ".flac", ".ogg", ".opus"]

-- | The audio/video containers whose embedded tags (title, author, date) `Annotation.Video` reads.
mediaExtensions :: IsString a => [a]
mediaExtensions = videoExtensions ++ videoContainerExtensions ++ audioExtensions

subtitleExtensions :: IsString a => [a]
subtitleExtensions = [".srt", ".ass"]

-- * Documents & data

documentExtensions :: IsString a => [a]
documentExtensions = [".pdf", ".epub", ".odt", ".ebt", ".txt", ".md", ".opml"]

-- | Office formats which `sync.sh` converts (with LibreOffice) to a '$FILE.html' twin, usable for in-browser viewing.
htmlSubstituteExtensions :: IsString a => [a]
htmlSubstituteExtensions = [".csv", ".doc", ".docx", ".ods", ".xls", ".xlsx"]

dataExtensions :: IsString a => [a]
dataExtensions = [".tsv", ".json", ".jsonl", ".xml", ".yaml", ".gtx", ".sqlite3", ".mdb", ".dat"]

-- | Web pages, page archives & templates.
webExtensions :: IsString a => [a]
webExtensions = [".html", ".htm", ".html5", ".maff", ".mht", ".swf", ".tmpl"]

codeExtensions :: IsString a => [a]
codeExtensions = [ ".R", ".r", ".css", ".hs", ".cabal", ".js", ".patch", ".diff", ".sh", ".php", ".conf", ".config", ".lean", ".py"
                 , ".el", ".java", ".wasm" ]

-- | Archives, disk images & opaque binary blobs (model checkpoints, parity files).
archiveExtensions :: IsString a => [a]
archiveExtensions = [".tar", ".zip", ".xz", ".img", ".bin", ".pkl", ".npz", ".onnx", ".pt", ".h5", ".weights", ".t7", ".par2"]

fontExtensions :: IsString a => [a]
fontExtensions = [".ttf", ".otf", ".woff", ".woff2", ".eot"]
