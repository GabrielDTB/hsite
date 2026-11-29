{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (forM_)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, nub, sort, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (Down))
import Hakyll
import Network.Wai.Application.Static (defaultFileServerSettings, ssMaxAge)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (dropFileName, dropTrailingPathSeparator, isPathSeparator, takeBaseName, takeDirectory, takeFileName, (</>))
import System.Process (proc, withCreateProcess)
import Text.Pandoc
  ( Extension (Ext_fenced_code_attributes, Ext_footnotes, Ext_gfm_auto_identifiers, Ext_implicit_header_references, Ext_smart),
    Extensions,
    ReaderOptions,
    WriterOptions,
    extensionsFromList,
    githubMarkdownExtensions,
    readerExtensions,
    writerExtensions,
  )
import Text.Pandoc.Highlighting (Style, breezeDark, styleToCss)
import WaiAppStatic.Types (MaxAge (NoCache))

--------------------------------------------------------------------------------
-- PERSONALIZATION

mySiteName :: String
mySiteName = "dendry"

mySiteRoot :: String
mySiteRoot = "https://dendry.net"

myFeedTitle :: String
myFeedTitle = "dendron"

myFeedDescription :: String
myFeedDescription = "blog"

myFeedAuthorName :: String
myFeedAuthorName = "Gabriel Talbert Bunt"

myFeedAuthorEmail :: String
myFeedAuthorEmail = "web@dendry.net"

myFeedRoot :: String
myFeedRoot = mySiteRoot

myFeedIdPrefix :: String
myFeedIdPrefix = "tag:dendry.net,2026:"

myCssTargets :: String
myCssTargets = "since 2015"

--------------------------------------------------------------------------------
-- CONFIG

-- Default configuration: https://github.com/jaspervdj/hakyll/blob/cd74877d41f41c4fba27768f84255e797748a31a/lib/Hakyll/Core/Configuration.hs#L101-L125
config :: Configuration
config =
  defaultConfiguration
    { destinationDirectory = "dist",
      ignoreFile = ignoreFile',
      previewHost = "127.0.0.1",
      previewPort = 8000,
      previewSettings = \path -> (defaultFileServerSettings path) {ssMaxAge = NoCache},
      providerDirectory = "src",
      storeDirectory = "ssg/_cache",
      tmpDirectory = "ssg/_tmp"
    }
  where
    ignoreFile' path
      | "." `isPrefixOf` fileName = False
      | "#" `isPrefixOf` fileName = True
      | "~" `isSuffixOf` fileName = True
      | ".swp" `isSuffixOf` fileName = True
      | otherwise = False
      where
        fileName = takeFileName path

--------------------------------------------------------------------------------
-- BUILD

main :: IO ()
main = do
  options <- defaultParser config
  case optCommand options of
    Watch h p False -> do
      let dir = destinationDirectory config
      createDirectoryIfMissing True dir
      withCreateProcess (proc "live-server" ["--host", h, "--port", show p, dir]) $ \_ _ _ _ ->
        hakyllWithArgs config (options {optCommand = Watch h p True}) rules
    _ -> hakyllWithArgs config options rules

rules :: Rules ()
rules = do
  forM_
    [ "CNAME",
      "favicon.ico",
      "robots.txt",
      "_config.yml",
      "images/*",
      "js/*",
      "fonts/*"
    ]
    $ \f -> match f $ do
      route idRoute
      compile copyFileCompiler

  match "css/*" $ do
    route idRoute
    compile $
      getResourceString
        >>= withItemBody (unixFilter "lightningcss" ["--minify", "--targets", myCssTargets])

  -- Main post compilation: produces /posts/<name>/<date>/ and /posts/<name>/drafts/<date>/
  -- and the same with latest for <date> for the newest revision, with redirects from older names
  match revisionPattern $ do
    route $ metadataRoute postRoute
    compile postCompiler

  named <- namedRevisions
  match (fromList (map fst (latestRevisions named))) $ version "latest" $ do
    route $ metadataRoute postRoute
    compile postCompiler

  createRedirects (latestRedirects named)

  forM_ (histories named) $ \(path, directory) ->
    create [fromFilePath path] $ do
      route idRoute
      compile (historyCompiler directory)

  match "index.html" $ do
    route idRoute
    compile $ do
      posts <- mapM load =<< currentRevisions "posts"
      drafts <- mapM load =<< currentRevisions "drafts"

      let indexCtx =
            listField "posts" postCtx (return posts)
              <> listField "drafts" postCtx (return drafts)
              <> constField "url" "/"
              <> constField "root" mySiteRoot
              <> constField "feedTitle" myFeedTitle
              <> constField "siteName" mySiteName
              <> defaultContext

      getResourceBody
        >>= applyAsTemplate indexCtx
        >>= loadAndApplyTemplate "templates/default.html" indexCtx
        >>= withItemBody (return . compressHtml)

  match "templates/*" $
    compile templateBodyCompiler

  create ["sitemap.xml"] $ do
    route idRoute
    compile $ do
      posts <- mapM load =<< currentRevisions "posts"

      let pages = posts
          sitemapCtx =
            constField "root" mySiteRoot
              <> constField "siteName" mySiteName
              <> listField "pages" postCtx (return pages)

      makeItem ("" :: String)
        >>= loadAndApplyTemplate "templates/sitemap.xml" sitemapCtx
        >>= withItemBody (return . compressHtml)

  create ["rss.xml"] $ do
    route idRoute
    compile $
      feedCompiler "rss" "%a, %d %b %Y %H:%M:%S UT" renderRssWithTemplates
        >>= withItemBody (return . compressHtml)

  create ["atom.xml"] $ do
    route idRoute
    compile $
      feedCompiler "atom" "%Y-%m-%dT%H:%M:%SZ" renderAtomWithTemplates
        >>= withItemBody (return . compressHtml)

  create ["css/code.css"] $ do
    route idRoute
    compile (makeStyle pandocHighlightStyle)

--------------------------------------------------------------------------------
-- COMPILER HELPERS

postCompiler :: Compiler (Item String)
postCompiler = do
  identifier <- setVersion Nothing <$> getUnderlying
  revisions <- revisionsIn (revisionDirectory identifier)
  posts <- revisionsIn (postDirectory identifier)
  let newer key chain
        | null chain || maximum chain == identifier = return mempty
        | otherwise = constField key <$> revisionUrl (setVersion (Just "latest") (maximum chain))
  latestPost <- newer "latestPost" posts
  latestDraft <- newer "latestDraft" (filter isDraft revisions)
  history <- dropFileName . dropTrailingPathSeparator <$> revisionUrl identifier
  let ctx =
        constField "type" "article"
          <> latestPost
          <> latestDraft
          <> (if length revisions > 1 then constField "history" history else mempty)
          <> postCtx

  pandocCompilerCustom
    >>= loadAndApplyTemplate "templates/post.html" ctx
    >>= saveSnapshot "content"
    >>= loadAndApplyTemplate "templates/default.html" ctx
    >>= withItemBody (return . compressHtml)

historyCompiler :: FilePath -> Compiler (Item String)
historyCompiler directory = do
  revisions <- reverse <$> revisionsIn directory
  let latest item
        | itemIdentifier item == maximum revisions = revisionUrl (setVersion (Just "latest") (itemIdentifier item))
        | otherwise = noResult "not the latest revision"
      ctx =
        listField "revisions" (field "latest" latest <> postCtx) (mapM load revisions)
          <> field "url" (revisionUrl . itemIdentifier)
          <> Context (\k args item -> unContext postCtx k args item {itemIdentifier = maximum revisions})

  makeItem ""
    >>= loadAndApplyTemplate "templates/revisions.html" ctx
    >>= loadAndApplyTemplate "templates/default.html" ctx
    >>= withItemBody (return . compressHtml)

makeStyle :: Style -> Compiler (Item String)
makeStyle =
  makeItem . compressCss . styleToCss

-- | Minify HTML: strip leading whitespace, remove blank lines, and join all
-- lines with a space — except inside <pre> blocks where newlines are
-- significant for rendering.
compressHtml :: String -> String
compressHtml html = go False processed
  where
    processed = filter (not . null) . map (dropWhile (`elem` [' ', '\t'])) . lines $ html
    go _ [] = ""
    go inPre (l : ls)
      | inPre && "</pre>" `isInfixOf` l = l ++ "\n" ++ go False ls
      | inPre = l ++ "\n" ++ go True ls
      | "<pre" `isInfixOf` l = l ++ "\n" ++ go (not $ "</pre>" `isInfixOf` l) ls
      | null ls = l
      | otherwise = l ++ " " ++ go False ls

--------------------------------------------------------------------------------
-- CONTEXT

feedCtx :: String -> Context String
feedCtx fmt =
  field "id" (return . (myFeedIdPrefix <>) . revisionId . itemIdentifier)
    <> publishedDateField "published" fmt
    <> dateField "updated" fmt
    <> titleCtx
    <> postCtx
    <> bodyField "description"

postCtx :: Context String
postCtx =
  constField "root" mySiteRoot
    <> constField "feedTitle" myFeedTitle
    <> constField "siteName" mySiteName
    <> titleCtx
    <> descriptionCtx
    <> publishedDateField "date" "%Y-%m-%d"
    <> dateField "updated" "%Y-%m-%d"
    <> field "url" (revisionUrl . itemIdentifier)
    <> field "permalink" (revisionUrl . setVersion Nothing . itemIdentifier)
    <> boolField "draft" (isDraft . itemIdentifier)
    <> defaultContext

-- | Extract the title from aliases[0]
titleCtx :: Context String
titleCtx =
  field "title" $ \item -> do
    metadata <- getMetadata (itemIdentifier item)
    case lookupStringList "aliases" metadata of
      Just (t : _) -> return $ replaceAmp t
      _ -> fail "no title (aliases[0]) found"

-- | Extract description from metadata
descriptionCtx :: Context String
descriptionCtx =
  field "desc" $ \item -> do
    metadata <- getMetadata (itemIdentifier item)
    case lookupString "description" metadata of
      Just d -> return d
      Nothing -> fail "no description found"

-- | Date field that reads from the first published revision, or from a draft itself
publishedDateField :: String -> String -> Context a
publishedDateField key fmt =
  Context $ \k args item -> do
    revisions <- revisionsIn (revisionDirectory (itemIdentifier item))
    let dated = if isDraft (itemIdentifier item) then itemIdentifier item else minimum revisions
    unContext (dateField key fmt) k args item {itemIdentifier = dated}

--------------------------------------------------------------------------------
-- TITLE HELPERS

replaceAmp :: String -> String
replaceAmp =
  replaceAll "&" (const "&amp;")

--------------------------------------------------------------------------------
-- PANDOC

pandocCompilerCustom :: Compiler (Item String)
pandocCompilerCustom =
  pandocCompilerWith pandocReaderOpts pandocWriterOpts

pandocExtensionsCustom :: Extensions
pandocExtensionsCustom =
  githubMarkdownExtensions
    <> extensionsFromList
      [ Ext_fenced_code_attributes,
        Ext_gfm_auto_identifiers,
        Ext_implicit_header_references,
        Ext_smart,
        Ext_footnotes
      ]

pandocReaderOpts :: ReaderOptions
pandocReaderOpts =
  defaultHakyllReaderOptions
    { readerExtensions = pandocExtensionsCustom
    }

pandocWriterOpts :: WriterOptions
pandocWriterOpts =
  defaultHakyllWriterOptions
    { writerExtensions = pandocExtensionsCustom
    }

pandocHighlightStyle :: Style
pandocHighlightStyle =
  breezeDark -- https://hackage.haskell.org/package/pandoc/docs/Text-Pandoc-Highlighting.html

--------------------------------------------------------------------------------
-- FEEDS

type FeedRenderer =
  FeedConfiguration ->
  Context String ->
  [Item String] ->
  Compiler (Item String)

feedCompiler :: String -> String -> (Template -> Template -> FeedRenderer) -> Compiler (Item String)
feedCompiler name fmt renderer = do
  feedTemplate <- loadBody (fromFilePath ("templates/" <> name <> ".xml"))
  itemTemplate <- loadBody (fromFilePath ("templates/" <> name <> "-item.xml"))
  renderer feedTemplate itemTemplate feedConfiguration (feedCtx fmt)
    =<< mapM (`loadSnapshot` "content")
    =<< currentRevisions "posts"

feedConfiguration :: FeedConfiguration
feedConfiguration =
  FeedConfiguration
    { feedTitle = myFeedTitle,
      feedDescription = myFeedDescription,
      feedAuthorName = myFeedAuthorName,
      feedAuthorEmail = myFeedAuthorEmail,
      feedRoot = myFeedRoot
    }

--------------------------------------------------------------------------------
-- CUSTOM ROUTES

-- | Route a revision to /posts/<name>/<date>/ or /posts/<name>/drafts/<date>/
-- and its "latest" version to the same with latest for <date>
postRoute :: Metadata -> Routes
postRoute metadata =
  customRoute $ \identifier ->
    revisionsPath (fromMaybe "untitled" (lookupString "name" metadata)) identifier
      </> fromMaybe (revisionDate identifier) (identifierVersion identifier)
      </> "index.html"

--------------------------------------------------------------------------------
-- REVISIONS

revisionPattern :: Pattern
revisionPattern = ("posts/*/*.md" .||. "posts/*/drafts/*.md") .&&. hasNoVersion

revisionId, postDirectory, revisionDirectory, revisionDate :: Identifier -> String
revisionId = takeWhile (not . isPathSeparator) . drop 1 . dropWhile (not . isPathSeparator) . toFilePath
postDirectory = ("posts" </>) . revisionId
revisionDirectory = takeDirectory . toFilePath
revisionDate = takeBaseName . toFilePath

isDraft :: Identifier -> Bool
isDraft identifier = revisionDirectory identifier /= postDirectory identifier

revisionsPath :: String -> Identifier -> FilePath
revisionsPath name identifier = "posts" </> name </> (if isDraft identifier then "drafts" else "")

revisionUrl :: Identifier -> Compiler String
revisionUrl identifier =
  maybe (fail $ "no route for " <> show identifier) (return . dropFileName . toUrl) =<< getRoute identifier

revisionsIn :: FilePath -> Compiler [Identifier]
revisionsIn directory =
  sort . filter ((== directory) . revisionDirectory) <$> getMatches revisionPattern

currentRevisions :: String -> Compiler [Identifier]
currentRevisions kind = do
  revisions <- getMatches revisionPattern
  let chain r = filter ((== revisionDirectory r) . revisionDirectory) revisions
      posts r = filter ((== postDirectory r) . revisionDirectory) revisions
  return
    [ setVersion (Just "latest") r
    | r <- sortOn (\r -> Down (revisionDate (if isDraft r then r else minimum (chain r)))) revisions,
      isDraft r == (kind == "drafts"),
      r == maximum (chain r),
      not (isDraft r) || null (posts r)
    ]

namedRevisions :: Rules [(Identifier, String)]
namedRevisions = do
  named <- mapM (\r -> (r,) <$> getMetadataField' r "name") =<< getMatches revisionPattern
  case [n | (r, n) <- named, (r', n') <- named, n == n', revisionId r /= revisionId r'] of
    name : _ -> fail $ "the name " <> show name <> " is used by more than one id"
    [] -> return named

latestRevisions :: [(Identifier, String)] -> [(Identifier, String)]
latestRevisions named =
  [(r, n) | (r, n) <- named, and [r' <= r | (r', _) <- named, revisionDirectory r' == revisionDirectory r]]

latestRedirects :: [(Identifier, String)] -> [(Identifier, String)]
latestRedirects named =
  nub
    [ (fromFilePath (revisionsPath n' r </> "latest" </> "index.html"), "/" <> revisionsPath n r </> "latest/")
    | (r, n) <- latestRevisions named,
      (r', n') <- named,
      revisionId r' == revisionId r,
      n' /= n
    ]

histories :: [(Identifier, String)] -> [(FilePath, FilePath)]
histories named =
  nub [(revisionsPath n r' </> "index.html", revisionDirectory r') | (r, n) <- named, (r', _) <- named, revisionId r' == revisionId r]
