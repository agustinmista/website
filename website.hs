{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad ((>=>))
import Data.Char (toLower)
import Data.List (intercalate, isSuffixOf, nub, sort, sortBy, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (comparing)
import Hakyll
import System.Environment (lookupEnv)
import System.FilePath
  ( takeBaseName
  , takeDirectory
  , takeExtension
  , takeFileName
  , (</>)
  )

-- * Website builder

main :: IO ()
main = do
  websiteUrl <- lookupEnvOrWarn "WEBSITE_URL"
  hakyllWith defaultConfiguration{providerDirectory = "website"} $ do
    -- Index page
    match "index.md" $ do
      let ctx =
            defaultContext
              <> recentPubsContext 5
              <> recentPostsContext 5
              <> recentPhotosContext 6
      route (setExtension "html")
      compile
        $ pandocCompiler
          >>= applyAsTemplate ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    -- Single-entry pages
    match "*.md" $ do
      let ctx = defaultContext
      route niceRoute
      compile
        $ pandocCompiler
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    -- Publications
    create ["pubs/index.html"] $ do
      let ctx = defaultContext <> allPubsContext
      route idRoute
      compile
        $ makeItem mempty
          >>= loadAndApplyTemplate "templates/pub-archive.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    match "pubs/*" $ version "pub" $ do
      let ctx = defaultContext
      route niceRoute
      compile
        $ pandocCompiler
          >>= loadAndApplyTemplate "templates/pub.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    -- Photos
    create ["photos/index.html"] $ do
      let ctx = defaultContext <> allCollectionsContext
      route idRoute
      compile
        $ makeItem mempty
          >>= loadAndApplyTemplate "templates/photo-archive.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    match "photos/*" $ version "collection" $ do
      let ctx = collectionItemContext
      route niceRoute
      compile
        $ pandocCompiler
          >>= loadAndApplyTemplate "templates/photo-collection.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    -- Blog
    create ["blog/index.html"] $ do
      let ctx = defaultContext <> allPostsContext
      route idRoute
      compile
        $ makeItem mempty
          >>= loadAndApplyTemplate "templates/post-archive.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    match "blog/*" $ version "post" $ do
      let ctx = defaultContext <> dateContext
      route niceRoute
      compile
        $ pandocCompiler
          >>= saveSnapshot "content"
          >>= loadAndApplyTemplate "templates/post.html" ctx
          >>= loadAndApplyTemplate "templates/default.html" ctx
          >>= cleanIndexUrls
          >>= relativizeUrls

    -- Atom RSS
    create ["atom.xml"] $ do
      let ctx = defaultContext <> postSnapshotsContext <> bodyField "description"
      route idRoute
      compile
        $ loadPostSnapshots
          >>= traverse (absolutizeUrls websiteUrl)
          >>= renderAtom (atomConfig websiteUrl) ctx

    -- Assets (images, pdfs, etc.)
    match "assets/**/*" $ do
      route idRoute
      compile copyFileCompiler

    -- Stylesheets
    match "css/*" $ do
      route idRoute
      compile compressCssCompiler

    -- Javascript
    match "js/*" $ do
      route idRoute
      compile copyFileCompiler

    -- Templates
    match "templates/*" $ do
      compile templateBodyCompiler

-- * Resource loaders

loadPubs :: Compiler [Item String]
loadPubs = loadAll ("pubs/*" .&&. hasVersion "pub")

loadPosts :: Compiler [Item String]
loadPosts = loadAll ("blog/*" .&&. hasVersion "post")

loadPostSnapshots :: Compiler [Item String]
loadPostSnapshots = loadAllSnapshots ("blog/*" .&&. hasVersion "post") "content"

loadCollections :: Compiler [Item String]
loadCollections = do
  items <- loadAll ("photos/*" .&&. hasVersion "collection")
  dated <- mapM (\item -> do value <- loadIsoDate item; return (value, item)) items
  return $ map snd $ sortBy (flip (comparing fst)) dated

-- * Contexts

-- ** Single item contexts

dateContext :: Context String
dateContext = dateField "date" "%B %e, %Y"

-- ** List contexts

mkListContext :: String -> Compiler [Item String] -> Maybe Int -> Context a
mkListContext name loader mbn = do
  listField name defaultContext $ do
    items <- recentFirst =<< loader
    return (maybe items (`take` items) mbn)

postsContext :: Maybe Int -> Context String
postsContext = mkListContext "posts" loadPosts

postSnapshotsContext :: Context String
postSnapshotsContext = mkListContext "post_snapshots" loadPostSnapshots Nothing

pubsContext :: Maybe Int -> Context String
pubsContext = mkListContext "pubs" loadPubs

allPostsContext :: Context String
allPostsContext = postsContext Nothing

allPubsContext :: Context String
allPubsContext = pubsContext Nothing

recentPostsContext :: Int -> Context String
recentPostsContext n = postsContext (Just n)

recentPubsContext :: Int -> Context String
recentPubsContext n = pubsContext (Just n)

-- ** Photo collections

data Photo = Photo
  { photoUrl :: String
  , photoCollectionSlug :: String
  , photoCollectionTitle :: String
  , photoCollectionDate :: String
  , photoCollectionDateIso :: String
  , photoCollectionLocation :: String
  , photoCollectionUrl :: String
  }

photoContext :: Context Photo
photoContext =
  mconcat
    [ field "url" (return . photoUrl . itemBody)
    , field "collectionSlug" (return . photoCollectionSlug . itemBody)
    , field "collectionTitle" (return . photoCollectionTitle . itemBody)
    , field "collectionDate" (return . photoCollectionDate . itemBody)
    , field "collectionDateIso" (return . photoCollectionDateIso . itemBody)
    , field "collectionLocation" (return . photoCollectionLocation . itemBody)
    , field "collectionUrl" (return . photoCollectionUrl . itemBody)
    ]

collectionItemContext :: Context String
collectionItemContext =
  mconcat
    [ field "date" (fmap formatCollectionDate . loadIsoDate)
    , field "dateIso" loadIsoDate
    , field "slug" (return . collectionSlug)
    , field "photoCount" collectionPhotoCount
    , field "cover" collectionCover
    , field "tagsAttr" collectionTagsAttr
    , listFieldWith "tags" (field "tag" (return . itemBody)) collectionTags
    , listFieldWith "photos" photoContext makeCollectionPhotos
    ]
    <> defaultContext

allCollectionsContext :: Context String
allCollectionsContext =
  listField "collections" collectionItemContext loadCollections
    <> field "tagFilter" renderTagFilterField

recentPhotosContext :: Int -> Context String
recentPhotosContext n =
  listField "recent_photos" photoContext (loadRecentPhotos n)

loadRecentPhotos :: Int -> Compiler [Item Photo]
loadRecentPhotos n = do
  collections <- loadCollections
  photos <- mapM makeCollectionPhotos collections
  return $ take n (concat photos)

collectionTags :: Item String -> Compiler [Item String]
collectionTags item = do
  tags <- collectionTagsRaw item
  mapM (makeItem . escapeHtml) tags

collectionTagsAttr :: Item String -> Compiler String
collectionTagsAttr item = do
  tags <- collectionTagsRaw item
  return $ escapeHtml $ intercalate "|" tags

collectionTagsRaw :: Item a -> Compiler [String]
collectionTagsRaw item = do
  md <- getMetadata (itemIdentifier item)
  return $ fromMaybe [] (lookupStringList "tags" md)

collectionPhotoCount :: Item String -> Compiler String
collectionPhotoCount item = do
  matches <- getMatches (collectionImagesPattern (collectionSlug item))
  return $ show $ length $ sortedImageFiles matches

collectionCover :: Item String -> Compiler String
collectionCover item = do
  let slug = collectionSlug item
  md <- getMetadata (itemIdentifier item)
  matches <- getMatches (collectionImagesPattern slug)
  let files = sortedImageFiles matches
      chosen = case lookupString "cover" md of
        Just requested | requested `elem` files -> requested
        _ -> case files of
          (first : _) -> first
          [] -> ""
  return $ case chosen of
    "" -> ""
    file -> "/assets/img/photos/" <> slug <> "/" <> file

makeCollectionPhotos :: Item a -> Compiler [Item Photo]
makeCollectionPhotos item = do
  let ident = itemIdentifier item
      slug = takeBaseName (toFilePath ident)
  md <- getMetadata ident
  matches <- getMatches (collectionImagesPattern slug)
  let files = sortedImageFiles matches
      title = fromMaybe slug (lookupString "title" md)
      dateIso = fromMaybe "" (lookupString "date" md)
      datePretty = formatCollectionDate dateIso
      location = fromMaybe "" (lookupString "location" md)
      collectionUrl = "/photos/" <> slug
      mkPhoto file =
        Photo
          { photoUrl = "/assets/img/photos/" <> slug <> "/" <> file
          , photoCollectionSlug = escapeHtml slug
          , photoCollectionTitle = escapeHtml title
          , photoCollectionDate = escapeHtml datePretty
          , photoCollectionDateIso = escapeHtml dateIso
          , photoCollectionLocation = escapeHtml location
          , photoCollectionUrl = escapeHtml collectionUrl
          }
  mapM (makeItem . mkPhoto) files

renderTagFilterField :: Item String -> Compiler String
renderTagFilterField _ = do
  items <- loadAll ("photos/*" .&&. hasVersion "collection") :: Compiler [Item String]
  tagLists <- mapM collectionTagsRaw items
  let tags = nub $ sort $ concat tagLists
  return $
    unlines $
      [ "<button type=\"button\" class=\"photo-filter-btn is-active\" data-photo-filter=\"*\" aria-pressed=\"true\">All</button>"
      ]
        <> map renderButton tags
  where
    renderButton tag =
      let safe = escapeHtml tag
       in "<button type=\"button\" class=\"photo-filter-btn\" data-photo-filter=\""
            <> safe
            <> "\" aria-pressed=\"false\">"
            <> safe
            <> "</button>"

-- ** Photo helpers

collectionSlug :: Item a -> String
collectionSlug = takeBaseName . toFilePath . itemIdentifier

loadIsoDate :: Item a -> Compiler String
loadIsoDate item = do
  md <- getMetadata (itemIdentifier item)
  return $ fromMaybe "" (lookupString "date" md)

collectionImagesPattern :: String -> Pattern
collectionImagesPattern slug = fromGlob $ "assets/img/photos/" <> slug <> "/*"

sortedImageFiles :: [Identifier] -> [FilePath]
sortedImageFiles idents =
  sortOn id
    [ takeFileName (toFilePath ident)
    | ident <- idents
    , isImageFile (toFilePath ident)
    ]

isImageFile :: FilePath -> Bool
isImageFile path =
  map toLower (drop 1 (takeExtension path))
    `elem` ["jpg", "jpeg", "png", "webp", "gif", "svg", "avif"]

formatCollectionDate :: String -> String
formatCollectionDate value =
  case splitOn '-' value of
    [year, month, day]
      | Just monthName <- lookup month dayNames ->
          monthName <> " " <> dropLeadingZero day <> ", " <> year
    _ -> value
  where
    dayNames =
      [ ("01", "January")
      , ("02", "February")
      , ("03", "March")
      , ("04", "April")
      , ("05", "May")
      , ("06", "June")
      , ("07", "July")
      , ("08", "August")
      , ("09", "September")
      , ("10", "October")
      , ("11", "November")
      , ("12", "December")
      ]
    dropLeadingZero ('0' : rest) | not (null rest) = rest
    dropLeadingZero ds = ds
    splitOn c str = case break (== c) str of
      (chunk, []) -> [chunk]
      (chunk, _ : rest) -> chunk : splitOn c rest

-- * Helpers

-- | The name of the index file.
index :: String
index = "index.html"

-- | Atom feed configuration
atomConfig :: String -> FeedConfiguration
atomConfig websiteUrl =
  FeedConfiguration
    { feedTitle = "Agustín Mista"
    , feedDescription = "Latest posts from my personal website"
    , feedAuthorName = "Agustín Mista"
    , feedAuthorEmail = "agustin@mista.me"
    , feedRoot = websiteUrl
    }

-- | Make all relative URLs in an item absolute, given a base domain.
--
-- Only used when generating the Atom feed.
absolutizeUrls :: String -> Item String -> Compiler (Item String)
absolutizeUrls domain item = return (fmap (relativizeUrlsWith domain) item)

-- | Strip the trailing @index.html@ from all URLs in an item.
--
-- For example, @\/foo\/bar\/index.html@ becomes @\/foo\/bar@. To be used
-- in conjunction with 'niceRoute'.
cleanIndexUrls :: Item String -> Compiler (Item String)
cleanIndexUrls item = return (fmap (withUrls cleanIndex) item)
  where
    cleanIndex url
      | index `isSuffixOf` url = take (length url - length index - 1) url
      | otherwise = url

-- | Route an identifier through a subfolder containing an @index.html@ file.
--
-- For example, @\/foo\/bar.md@ becomes @\/foo\/bar\/index.html@.
niceRoute :: Routes
niceRoute = customRoute $ \ident ->
  takeDirectory (toFilePath ident)
    </> takeBaseName (toFilePath ident)
    </> index

-- | Look up an environment variable, returning the empty string if undefined.
lookupEnvOrWarn :: String -> IO String
lookupEnvOrWarn key = do
  mb <- lookupEnv key
  case mb of
    Nothing -> do
      putStrLn $ "WARNING: missing environment variable " <> key
      return ""
    Just val -> do
      return val
