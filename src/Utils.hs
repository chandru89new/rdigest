{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use section" #-}
{-# HLINT ignore "Use <&>" #-}
{-# HLINT ignore "Use <$>" #-}
{-# HLINT ignore "Use lambda-case" #-}
{-# HLINT ignore "Redundant bracket" #-}

-- | Pure helpers: parsing feeds, dates, URLs and OPML. Nothing here has effects.
module Utils where

import Control.Applicative
import qualified Data.ByteString.Char8 as BS
import Data.ByteString.Lazy (ByteString)
import qualified Data.Map as Map
import Data.Maybe
import Data.String (IsString (fromString))
import Data.Text hiding (show)
import Data.Text.Encoding
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time
import Network.URI
import Text.HTML.TagSoup
import Text.XML
import Types

extractTitleFromFeedUrl :: URL -> BS.ByteString -> String
extractTitleFromFeedUrl url' contents =
  let tags = parseTags (decodeUtf8 contents)
   in case getInnerText $ takeBetween "<title>" "</title>" tags of
        "" -> url'
        x -> x

extractLinkFromFeedYtUrl :: URL -> BS.ByteString -> String
extractLinkFromFeedYtUrl url' contents =
  let tags = parseTags (decodeUtf8 contents)
   in case getInnerText $ takeBetween "<uri>" "</uri>" tags of
        "" -> url'
        x -> x

extractLinkFromFeedUrl :: URL -> BS.ByteString -> String
extractLinkFromFeedUrl url' contents =
  let tags = parseTags (decodeUtf8 contents)
   in case getInnerText $ takeBetween "<link>" "</link>" tags of
        "" -> url'
        x -> x

getInnerText :: [Tag Text] -> String
getInnerText = unpack . strip . innerText

trim :: String -> String
trim = unpack . strip . pack

takeBetween :: String -> String -> [Tag Text] -> [Tag Text]
takeBetween start end tags = Prelude.takeWhile (~/= end) $ Prelude.dropWhile (~/= start) tags

extractFeedItems :: BS.ByteString -> Maybe [FeedItem]
extractFeedItems c =
  -- Single pass over the tag stream. Scanning twice (once for <item>, once for
  -- <entry>) forced the whole lexed document to be materialised and retained,
  -- which cost ~100 bytes per character of feed text.
  let tags = parseTags (decodeUtf8With lenientDecode c)
      isItemStart t = t ~== ("<item>" :: String) || t ~== ("<entry>" :: String) -- <entry> is for atom/youtube feeds
   in case partitions isItemStart tags of
        [] -> Nothing
        xs -> Just $ Prelude.map extractFeedItem xs

extractFeedItem :: [Tag Text] -> FeedItem
extractFeedItem tags =
  let title' = getInnerText $ takeBetween "<title>" "</title>" tags
      linkFromYtFeed = extractLinkHref tags -- youtube specific
      link' = nothingIfEmpty . getInnerText $ takeBetween "<link>" "</link>" tags
      pubDate = nothingIfEmpty . getInnerText $ takeBetween "<pubDate>" "</pubDate>" tags
      publishedDate = nothingIfEmpty . getInnerText $ takeBetween "<published>" "</published>" tags
      updatedDate = nothingIfEmpty . getInnerText $ takeBetween "<updated>" "</updated>" tags
      updated' = pubDate <|> publishedDate <|> updatedDate
   in FeedItem{title = title', link = link' <|> linkFromYtFeed, updated = updated' >>= parseDate}

extractLinkHref :: [Tag Text] -> Maybe String
extractLinkHref tags =
  let links = extractBetweenTag "link" tags
   in case links of
        (h : _) -> Just $ unpack $ fromAttrib "href" h
        _ -> Nothing

extractBetweenTag :: Text -> [Tag Text] -> [Tag Text]
extractBetweenTag tag tags =
  let startTag = TagOpen tag []
      endTag = TagClose tag
   in Prelude.takeWhile (~/= endTag) $ Prelude.dropWhile (~/= startTag) tags

extractXmlUrl :: Tag Text -> (Maybe String)
extractXmlUrl tag =
  let xs = extractBetweenTag "outline" [tag]
   in case xs of
        (h : _) -> (Just $ unpack $ fromAttrib "xmlUrl" h)
        _ -> (Nothing)

extractXmlUrlsFromOpmlString :: String -> [Maybe String]
extractXmlUrlsFromOpmlString c =
  let tags = Prelude.filter (isTagOpenName "outline") (parseTags (pack c))
   in Prelude.map extractXmlUrl tags

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = Prelude.take n xs : Utils.chunksOf n (Prelude.drop n xs)

toMicroseconds :: Int -> Int
toMicroseconds x = x * 1000 * 1000

parseDate :: String -> Maybe Day
parseDate datetime = fmap utctDay $ firstJust $ Prelude.map tryParse [fmt1, fmt2, fmt3, fmt4, fmt5, fmt6]
 where
  fmt1 = "%Y-%m-%dT%H:%M:%S%z"
  fmt2 = "%a, %d %b %Y %H:%M:%S %z"
  fmt3 = "%a, %d %b %Y %H:%M:%S %Z"
  fmt4 = "%Y-%m-%dT%H:%M:%S%Z"
  fmt5 = "%Y-%m-%dT%H:%M:%S%Q%z"
  fmt6 = "%Y-%m-%dT%H:%M:%S%Q%Z"
  tryParse fmt = parseTimeM True defaultTimeLocale fmt datetime :: Maybe UTCTime
  firstJust :: [Maybe a] -> Maybe a
  firstJust xs = go xs Nothing
   where
    go [] acc = acc
    go (x : xs_) acc = case x of
      Just y -> Just y
      Nothing -> go xs_ acc

replaceContent :: String -> String -> String -> String
replaceContent pattern replaceWith content = unpack $ replace (pack pattern) (pack replaceWith) (pack content)

showDay :: Day -> String
showDay = formatTime defaultTimeLocale "%B %d, %Y"

nothingIfEmpty :: (Foldable t) => t a -> Maybe (t a)
nothingIfEmpty a = if Prelude.null a then Nothing else Just a

parseURL :: String -> Maybe URL
parseURL url' = case parseURI url' of
  Just uri -> (if uriScheme uri `Prelude.elem` ["http:", "https:"] then Just url' else Nothing)
  Nothing -> Nothing

extractRssLinkTag :: [Tag Text] -> [Tag Text]
extractRssLinkTag = Prelude.filter (\t -> isRssLink t || isAtomLink t)
 where
  isRssLink (TagOpen "link" attrs) = fromAttrib "type" (TagOpen "link" attrs) == "application/rss+xml"
  isRssLink _ = False
  isAtomLink (TagOpen "link" attrs) = fromAttrib "type" (TagOpen "link" attrs) == "application/atom+xml"
  isAtomLink _ = False

getTitleAndWebsiteLink :: URL -> BS.ByteString -> (String, String)
getTitleAndWebsiteLink url' contents = do
  let title' = extractTitleFromFeedUrl url' contents
  let website = if "youtube.com/feeds/videos.xml" `isInfixOf` (pack url') then extractLinkFromFeedYtUrl url' contents else extractLinkFromFeedUrl url' contents
  (title', website)

makeOpmlOutlineItem :: (URL, Maybe String) -> String
makeOpmlOutlineItem (url', title') =
  "<outline " ++ Prelude.unwords attrs ++ " />"
 where
  attrs = [toAttrib "title" (fromMaybe "" title'), toAttrib "text" (fromMaybe "" title'), toAttrib "xmlUrl" url', toAttrib "type" "rss", toAttrib "version" "RSS"]
  toAttrib attrib val = attrib ++ "=" ++ "\"" ++ val ++ "\""

generatelOpmlFile :: [(URL, Maybe String)] -> ByteString
generatelOpmlFile urls =
  renderLBS def (Document prologue root [])
 where
  prologue = Prologue [] Nothing []
  root = Element "opml" (Map.singleton "version" "2.0") [NodeElement $ Element "body" Map.empty items]
  items = Prelude.map (\(url', title') -> NodeElement $ Element "outline" (Map.fromList [("xmlUrl", fromString url'), ("title", fromString (fromMaybe "" title')), ("text", fromString (fromMaybe "" title'))]) []) urls

renderAppError :: AppError -> String
renderAppError err = case err of
  FetchError msg -> "Error fetching URL: " ++ msg
  DatabaseError msg -> "Database error: " ++ msg
  FeedParseError msg -> "Error parsing feed: " ++ msg
  ArgError msg -> "Argument error: " ++ msg
  DigestError msg -> "Digest error: " ++ msg
  NotifyError msg -> "Notification error: " ++ msg
  GeneralError msg -> "Error: " ++ msg
