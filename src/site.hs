{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE ViewPatterns #-}

import ChaoDoc
import Control.Monad (filterM)
import qualified Data.Text as T
import Data.Time (getCurrentTime, hoursToTimeZone, localDay, toGregorian, utcToLocalTime)
import Hakyll
import System.FilePath
import Text.Pandoc hiding (getCurrentTime)
import Text.Pandoc.Walk (walk)
import Text.Pandoc.XML (escapeStringForXML)

--------------------------------------------------------------------------------
-- https://www.rohanjain.in/hakyll-clean-urls/
cleanRoute :: Routes
cleanRoute = customRoute createIndexRoute
  where
    createIndexRoute ident = takeDirectory p </> takeBaseName p </> "index.html"
      where
        p = toFilePath ident

cleanIndexHtmls :: Item String -> Compiler (Item String)
cleanIndexHtmls = return . fmap (replaceAll pattern replacement)
  where
    pattern :: String = "/index.html"
    replacement :: String -> String = const "/"

--------------------------------------------------------------------------------

config :: Configuration
config =
  defaultConfiguration
    { ignoreFile = \path ->
        ignoreFile defaultConfiguration path
          || ".git" `elem` splitDirectories (normalise path)
    }

main :: IO ()
main = hakyllWith config $ do
  match "images/**" $ do
    route idRoute
    compile copyFileCompiler

  match "math-macros.tex" $ compile getResourceBody
  match "bib_style.csl" $ compile cslCompiler
  match "reference.bib" $ compile biblioCompiler

  match "fonts/*.woff2" $ do
    route idRoute
    compile copyFileCompiler

  match "favicon.ico" $ do
    route idRoute
    compile copyFileCompiler

  match "404.html" $ do
    route cleanRoute
    compile copyFileCompiler

  match "css/*" $ do
    route idRoute
    compile compressCssCompiler

  match "about.md" $ do
    route cleanRoute
    compile $ do
      now <- recompilingUnsafeCompiler getCurrentTime
      let (year, month, _) = toGregorian . localDay $ utcToLocalTime (hoursToTimeZone 8) now
          phdYear = year - 2024 + if month >= 9 then 1 else 0
      about <- writePandocWith chaoDocWrite . fmap (setPhdYear phdYear) <$> chaoDocPandocCompiler
      loadAndApplyTemplate "templates/about.html" defaultContext about
        >>= relativizeUrls

  -- build up tags
  tags <- buildTags "posts/*" (fromCapture "tags/*.html")
  tagsRules tags $ \tag pattern -> do
    let title = "Posts tagged \"" ++ tag ++ "\""
    route cleanRoute
    compile $ do
      posts <- recentFirst =<< loadAll pattern
      let ctx =
            constField "title" title
              `mappend` listField "posts" (postCtxWithTags tags) (return posts)
              `mappend` defaultContext
      makeItem ""
        >>= loadAndApplyTemplate "templates/tag.html" ctx
        >>= loadAndApplyTemplate "templates/default.html" ctx
        >>= relativizeUrls

  create ["tags.html"] $ do
    route cleanRoute
    compile $ do
      makeItem ""
        >>= loadAndApplyTemplate "templates/tags.html" (defaultCtxWithTags tags)
        >>= loadAndApplyTemplate "templates/default.html" (defaultCtxWithTags tags)

  match "posts/*" $ do
    route cleanRoute
    compile $ do
      tocCtx <- getTocCtx (postCtxWithTags tags)
      chaoDocCompiler
        >>= loadAndApplyTemplate "templates/post.html" tocCtx
        >>= saveSnapshot "content"
        >>= loadAndApplyTemplate "templates/default.html" tocCtx
        >>= relativizeUrls
  --    >>= katexFilter

  create ["rss.xml"] $ do
    route idRoute
    compile $ do
      posts <- fmap (take 20) . recentFirst =<< loadPublishedPostSnapshots
      renderRss feedConfiguration feedCtx posts

  create ["archive.html"] $ do
    route cleanRoute
    compile $ do
      posts <- recentFirst =<< loadAll "posts/*"
      let archiveCtx =
            listField "posts" postCtx (return posts)
              `mappend` constField "title" "Archives"
              `mappend` defaultContext
      makeItem ""
        >>= loadAndApplyTemplate "templates/archive.html" archiveCtx
        >>= loadAndApplyTemplate "templates/index.html" archiveCtx
        >>= relativizeUrls
        >>= cleanIndexHtmls

  match "index.html" $ do
    route idRoute
    compile $ do
      posts <- recentFirst =<< loadAll "posts/*"
      let indexCtx =
            constField "title" (feedTitle feedConfiguration)
              `mappend` boolField "isHome" (const True)
              `mappend` listField "posts" postCtx (return posts)
              `mappend` defaultContext
      getResourceBody
        >>= applyAsTemplate indexCtx
        >>= loadAndApplyTemplate "templates/index.html" indexCtx
        >>= relativizeUrls
        >>= cleanIndexHtmls

  match ("templates/*" .&&. complement "templates/notes.html") $ compile templateBodyCompiler

  create ["sitemap.xml"] $ do
    route idRoute
    compile $ do
      let locationCtx = field "loc" (fmap (T.unpack . escapeStringForXML . T.pack) . sitemapUrl)
          sitemapCtx :: Context String
          sitemapCtx = listField "pages" locationCtx loadSitemapPages
      makeItem "" >>= loadAndApplyTemplate "templates/sitemap.xml" sitemapCtx

  create ["sitemap.txt"] $ do
    route idRoute
    compile $ do
      urls <- mapM sitemapUrl =<< loadSitemapPages
      makeItem (unlines urls)

  create ["robots.txt"] $ do
    route idRoute
    compile $ makeItem $ unlines ["User-agent: *", "Allow: /", "", "Sitemap: " <> siteRoot <> "/sitemap.xml"]

--------------------------------------------------------------------------------

setPhdYear :: Integer -> Pandoc -> Pandoc
setPhdYear year = walk updateSpan
  where
    updateSpan (Span attr@("phd-year", _, _) _) =
      Span attr [Str (ordinal <> "-year")]
    updateSpan inline = inline

    ordinal = case lookup year (zip [1 ..] wordsByYear) of
      Just word -> word
      Nothing -> T.pack (show year) <> suffix

    wordsByYear :: [T.Text]
    wordsByYear =
      [ "first", "second", "third", "fourth", "fifth",
        "sixth", "seventh", "eighth", "ninth", "tenth"
      ]

    suffix :: T.Text
    suffix
      | year `mod` 100 `elem` [11, 12, 13] = "th"
      | otherwise = case year `mod` 10 of
          1 -> "st"
          2 -> "nd"
          3 -> "rd"
          _ -> "th"

isZhField :: Context String
isZhField = boolFieldM "isZh" isZh
  where
    isZh :: Item String -> Compiler Bool
    isZh item = do
      maybeLang <- getMetadataField (itemIdentifier item) "lang"
      return (maybeLang == Just "zh")

postCtx :: Context String
postCtx =
  dateField "date" "%B %e, %Y"
    <> dateField "date" "%Y-%m-%d"
    <> isZhField
    <> boolFieldM "noIndex" isHiddenOrDraft
    <> defaultContext

postCtxWithTags :: Tags -> Context String
postCtxWithTags tags = tagsField "tags" tags `mappend` postCtx

feedConfiguration :: FeedConfiguration
feedConfiguration =
  FeedConfiguration
    { feedTitle = "sxlxc",
      feedDescription = "Articles from Yu Cong's blog",
      feedAuthorName = "Yu Cong",
      feedAuthorEmail = "sxlxcsxlxc+blog@gmail.com",
      feedRoot = siteRoot
    }

feedCtx :: Context String
feedCtx = cleanUrlField "url" <> postCtx <> bodyField "description"

siteRoot :: String
siteRoot = "https://sxlxc.pages.dev"

loadSitemapPages :: Compiler [Item String]
loadSitemapPages = do
  pages <- loadAll (fromList ["index.html", "about.md", "archive.html", "tags.html"])
  posts <- filterM (fmap not . isHiddenOrDraft) =<< loadAll "posts/*"
  pure (pages <> posts)

sitemapUrl :: Item String -> Compiler String
sitemapUrl = fmap (siteRoot <>) . cleanItemUrl

cleanUrlField :: String -> Context a
cleanUrlField key = field key cleanItemUrl

cleanItemUrl :: Item a -> Compiler String
cleanItemUrl = fmap (maybe "" (cleanIndexUrl . toUrl . normalise)) . getRoute . itemIdentifier

cleanIndexUrl :: String -> String
cleanIndexUrl = replaceAll "/index.html" (const "/")

loadPublishedPostSnapshots :: Compiler [Item String]
loadPublishedPostSnapshots =
  filterM (fmap not . isHiddenOrDraft) =<< loadAllSnapshots "posts/*" "content"

isHiddenOrDraft :: Item a -> Compiler Bool
isHiddenOrDraft item = do
  hidden <- hasTruthyMetadataField "hide" item
  draft <- hasTruthyMetadataField "draft" item
  pure (hidden || draft)

hasTruthyMetadataField :: String -> Item a -> Compiler Bool
hasTruthyMetadataField key item =
  maybe False metadataValueIsTruthy
    <$> getMetadataField (itemIdentifier item) key

metadataValueIsTruthy :: String -> Bool
metadataValueIsTruthy =
  (`notElem` ["", "false", "no", "0"])
    . T.unpack
    . T.toLower
    . T.strip
    . T.pack

defaultCtxWithTags :: Tags -> Context String
defaultCtxWithTags tags = listField "tags" tagsCtx getAllTags <> defaultContext
  where
    getAllTags :: Compiler [Item (String, [Identifier])]
    getAllTags = pure . map mkItem $ tagsMap tags
      where
        mkItem :: (String, [Identifier]) -> Item (String, [Identifier])
        mkItem x@(t, _) = Item (tagsMakeId tags t) x
    tagsCtx =
      listFieldWith "posts" (postCtxWithTags tags) getPosts
        <> metadataField
        <> urlField "url"
        <> pathField "path"
        <> titleField "title"
        <> missingField
      where
        getPosts ::
          Item (String, [Identifier]) ->
          Compiler [Item String]
        getPosts (itemBody -> (_, is)) = mapM load is

-- toc from https://github.com/slotThe/slotThe.github.io
getTocCtx :: Context a -> Compiler (Context a)
getTocCtx ctx = do
  noToc <- (Just "true" ==) <$> (getUnderlying >>= (`getMetadataField` "no-toc"))
  writerOpts <- mkTocWriter defaultHakyllWriterOptions
  toc <- writePandocWith writerOpts <$> chaoDocPandocCompiler
  pure $
    mconcat
      [ ctx,
        constField "toc" $ killLinkIds (itemBody toc),
        if noToc then boolField "no-toc" (pure noToc) else mempty
      ]
  where
    mkTocWriter :: WriterOptions -> Compiler WriterOptions
    mkTocWriter writerOpts = do
      tmpl <- either (const Nothing) Just <$> unsafeCompiler (compileTemplate "" "$toc$")
      pure $
        writerOpts
          { writerTableOfContents = True,
            writerNumberSections = True,
            writerTOCDepth = 2,
            writerTemplate = tmpl,
            writerMathMethod = MathML
          }

    asTxt :: (T.Text -> T.Text) -> String -> String
    asTxt f = T.unpack . f . T.pack

    killLinkIds :: String -> String
    killLinkIds = asTxt (mconcat . go . T.splitOn "id=\"toc-")
      where
        go :: [T.Text] -> [T.Text]
        go = \case
          [] -> []
          x : xs -> x : map (T.drop 1 . T.dropWhile (/= '\"')) xs
