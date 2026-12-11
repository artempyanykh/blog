-- -*- tab-width: 2; -*-
--------------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}

import Control.Monad (forM)
import Data.Char (isSpace, toLower)
import Data.List (dropWhileEnd, groupBy, intercalate, isPrefixOf)
import Data.Function (on)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Hakyll
import Text.Pandoc.Options

--------------------------------------------------------------------------------
siteRoot :: String
siteRoot = "https://pianykh.com/blog"

-- How many posts get a full teaser on the front page.
latestCount :: Int
latestCount = 3

main :: IO ()
main =
  hakyllWith myConfiguration $ do
    match "images/**" $ do
      route idRoute
      compile copyFileCompiler

    match "scripts/**" $ do
      route idRoute
      compile copyFileCompiler

    match "talks/**" $ do
      route idRoute
      compile copyFileCompiler

    match "css/*" $ do
      route idRoute
      compile compressCssCompiler

    topics <- buildTagsWith getTopics "posts/*" (fromCapture "topics/*.html" . slug)

    let postCtx = postCtxWith topics

    match (fromList ["about.html", "talks.html"]) $ do
      route idRoute
      compile $
        pandocCompiler
          >>= loadAndApplyTemplate "templates/page.html" myDefaultContext
          >>= loadAndApplyTemplate "templates/default.html" myDefaultContext
          >>= relativizeUrls

    match "posts/*" $ do
      route $ setExtension "html"
      compile $
        myPandocCompiler
          >>= saveSnapshot "content"
          >>= loadAndApplyTemplate "templates/post.html" (neighbourCtx <> postCtx)
          >>= loadAndApplyTemplate "templates/default.html" (constField "is_post" "true" <> postCtx)
          >>= relativizeUrls

    tagsRules topics $ \topic pat -> do
      route idRoute
      compile $ do
        posts <- recentFirst =<< loadAllSnapshots pat "content"
        years <- groupByYear posts
        let ctx =
              constField "title" ("Topic: " ++ topic)
                <> yearsField postCtx years
                <> myDefaultContext
        makeItem ""
          >>= loadAndApplyTemplate "templates/post-index.html" ctx
          >>= loadAndApplyTemplate "templates/page.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= relativizeUrls

    create ["archive.html"] $ do
      route idRoute
      compile $ do
        posts <- recentFirst =<< loadAllSnapshots "posts/*" "content"
        years <- groupByYear posts
        let ctx =
              constField "title" "Archive"
                <> yearsField postCtx years
                <> myDefaultContext
        makeItem ""
          >>= loadAndApplyTemplate "templates/post-index.html" ctx
          >>= loadAndApplyTemplate "templates/page.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= relativizeUrls

    match "index.html" $ do
      route idRoute
      compile $ do
        posts <- recentFirst =<< loadAllSnapshots "posts/*" "content"
        let (latest, earlier) = splitAt latestCount posts
        years <- groupByYear earlier
        let indexCtx =
              listField "posts" postCtx (return latest)
                <> yearsField postCtx years
                <> constField "title" "Lab notes"
                <> constField "is_home" "true"
                <> myDefaultContext

        getResourceBody
          >>= applyAsTemplate indexCtx
          >>= loadAndApplyTemplate "templates/default.html" indexCtx
          >>= relativizeUrls

    create ["atom.xml"] $ do
      route idRoute
      compile $ do
        posts <- fmap (take 20) . recentFirst =<< loadAllSnapshots "posts/*" "content"
        let feedCtx = bodyField "description" <> postCtx
        renderAtom feedConfiguration feedCtx (map (fmap absolutizeUrls) posts)

    match "templates/*" $ compile templateBodyCompiler

--------------------------------------------------------------------------------
-- Contexts

myDefaultContext :: Context String
myDefaultContext =
  constField "github_username" "artempyanykh"
    <> constField "linkedin_username" "artempyanykh"
    <> constField "twitter_username" "artem_pyanykh"
    <> constField "site_root" siteRoot
    <> defaultContext

postCtxWith :: Tags -> Context String
postCtxWith topics =
  dateField "date" "%B %e, %Y"
    <> dateField "shortdate" "%b %e"
    <> dateField "isodate" "%Y-%m-%d"
    <> teaserField "teaser" "content"
    <> readingTimeField "readingtime"
    <> topicsField "topics" topics
    <> linkField "link"
    <> myDefaultContext

-- | Where a post's title should lead: its own page, or wherever it redirects.
linkField :: String -> Context a
linkField key = field key (fmap fst . postLink . itemIdentifier)

postLink :: Identifier -> Compiler (String, String)
postLink ident = do
  redirect <- getMetadataField ident "redirect"
  title <- getMetadataField ident "title"
  route' <- getRoute ident
  let url = case (redirect, route') of
        (Just r, _) -> r
        (_, Just r) -> toUrl r
        _ -> "/"
  return (url, maybe "" escapeHtml title)

-- | Estimated reading time in minutes, at ~220 words per minute. Absent for
-- very short posts (typically a video or a link to slides), where a reading
-- time would mislead. Embedded stylesheets and scripts are not prose and are
-- left out of the count.
readingTimeField :: String -> Context String
readingTimeField key = field key $ \item ->
  let prose = dropElement "style" . dropElement "script" $ itemBody item
      wordCount = length . words $ stripTags prose
      minutes = (wordCount + 219) `div` 220
   in if minutes < 2 then noResult "too short" else return (show minutes)

-- | Remove every @<name ...>...</name>@ element, contents included.
dropElement :: String -> String -> String
dropElement name = go
  where
    open = '<' : name
    close = "</" ++ name ++ ">"
    go [] = []
    go s@(c : cs)
      | open `isPrefixOf` s = go (skip s)
      | otherwise = c : go cs
    skip [] = []
    skip s@(_ : cs)
      | close `isPrefixOf` s = drop (length close) s
      | otherwise = skip cs

--------------------------------------------------------------------------------
-- Topics (the @category@ metadata field, comma separated)

getTopics :: (MonadMetadata m) => Identifier -> m [String]
getTopics ident = do
  metadata <- getMetadata ident
  return $ maybe [] (filter (not . null) . map trim . splitAll ",") (lookupString "category" metadata)
  where
    trim = dropWhileEnd isSpace . dropWhile isSpace

slug :: String -> String
slug = map (\c -> if isSpace c then '-' else toLower c)

topicsField :: String -> Tags -> Context a
topicsField key topics = field key $ \item -> do
  names <- getTopics (itemIdentifier item)
  if null names
    then noResult "no topics"
    else do
      links <- forM names $ \name -> do
        route' <- getRoute (tagsMakeId topics name)
        return $ case route' of
          Just r -> "<a href=\"" ++ toUrl r ++ "\">" ++ escapeHtml name ++ "</a>"
          Nothing -> escapeHtml name
      return $ intercalate " <span class=\"sep\">&middot;</span> " links

--------------------------------------------------------------------------------
-- Older / newer navigation between posts

neighbourCtx :: Context String
neighbourCtx =
  neighbour "older" (\ident ids -> lookup ident (zip (drop 1 ids) ids))
    <> neighbour "newer" (\ident ids -> lookup ident (zip ids (drop 1 ids)))
  where
    neighbour name pick =
      field (name ++ "_url") (fmap fst . resolve pick)
        <> field (name ++ "_title") (fmap snd . resolve pick)
    resolve pick item = do
      ids <- sortChronological =<< getMatches "posts/*"
      case pick (itemIdentifier item) ids of
        Just ident -> postLink ident
        Nothing -> noResult "no neighbour"

--------------------------------------------------------------------------------
-- Year-grouped listings

groupByYear :: [Item String] -> Compiler [Item (String, [Item String])]
groupByYear posts = do
  withYears <- forM posts $ \post -> do
    time <- getItemUTC defaultTimeLocale (itemIdentifier post)
    return (formatTime defaultTimeLocale "%Y" time, post)
  mapM makeItem
    [ (fst (head grp), map snd grp)
      | grp <- groupBy ((==) `on` fst) withYears
    ]

yearsField :: Context String -> [Item (String, [Item String])] -> Context a
yearsField postCtx years =
  listField
    "years"
    ( field "year" (return . fst . itemBody)
        <> listFieldWith "posts" postCtx (return . snd . itemBody)
    )
    (return years)

--------------------------------------------------------------------------------
-- Feed

feedConfiguration :: FeedConfiguration
feedConfiguration =
  FeedConfiguration
    { feedTitle = "Lab notes",
      feedDescription = "Notes on compilers, systems programming, and whatever else I find interesting.",
      feedAuthorName = "Artem Pianykh",
      feedAuthorEmail = "",
      feedRoot = siteRoot
    }

-- | Feed readers have no notion of the site root, so root-relative links in
-- post bodies have to be spelled out in full.
absolutizeUrls :: String -> String
absolutizeUrls = withUrls $ \url ->
  if "/" `isPrefixOf` url && not ("//" `isPrefixOf` url)
    then siteRoot ++ url
    else url

--------------------------------------------------------------------------------
-- Pandoc

myWriterOptions :: WriterOptions
myWriterOptions =
  defaultHakyllWriterOptions
    { writerHTMLMathMethod = MathJax "//cdn.mathjax.org/mathjax/latest/MathJax.js?config=TeX-AMS-MML_HTMLorMML"
    }

myPandocCompiler :: Compiler (Item String)
myPandocCompiler = pandocCompilerWith defaultHakyllReaderOptions myWriterOptions

myConfiguration :: Configuration
myConfiguration = defaultConfiguration {deployCommand = "rm -rf ../blog && cp -r _site ../blog"}
