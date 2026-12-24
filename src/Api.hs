{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

-- | The RPC endpoint, as a function from request to response.
module Api (handleRpc, errorResponse) where

import Control.Monad (join)
import Control.Monad.Except (catchError)
import Data.Aeson
import Data.Aeson.Types (parseMaybe)
import Effects
import Feeds
import Network.HTTP.Types.Status
import Types

handleRpc :: (App m) => RpcRequest -> m ApiResponse
handleRpc request = route request `catchError` (pure . errorResponse status400)

route :: (App m) => RpcRequest -> m ApiResponse
route request@RpcRequest{..} = case (reqResource, reqAction) of
  (Health, Test) -> pure $ ok $ object ["status" .= ("ok" :: String)]
  (Feeds, Get) -> withRequest reqData $ \(FeedId feedId) ->
    maybe (errorResponse status404 $ GeneralError "No feeds found.") (ok . toJSON) <$> getFeed feedId
  (Feeds, List) -> withPageParams reqData $ \pageParams -> do
    feeds <- listFeeds pageParams
    total <- countFeeds
    pure $ ok $ object ["feeds" .= feeds, "params" .= pageParams, "total" .= total]
  (Feeds, Add) -> case reqData >>= parseMaybe (withObject "" (.: "urls")) of
    Just (feedUrl : _) -> do
      (feedId, addedUrl) <- insertFeed feedUrl
      pure $ ok $ object ["id" .= feedId, "url" .= addedUrl]
    _ -> pure $ errorResponse status400 $ GeneralError "Need at least one url in the `urls`."
  (Feeds, Remove) -> withRequest reqData $ \feedUrl -> noContent <$ removeFeed feedUrl
  (Feeds, Refresh) -> noContent <$ updateAllFeeds
  (Feeds, Import) -> withRequest reqData $ \opml ->
    noContent <$ runInBackground (() <$ importFeeds opml)
  (Links, List) -> withPageParams reqData $ \pageParams -> do
    let feedId = join $ reqData >>= parseMaybe (withObject "req" (.:? "feed_id"))
    links <- listLinks pageParams feedId
    pure $ ok $ object ["links" .= links, "params" .= pageParams]
  (Links, MarkAsSeen) -> case reqData of
    Nothing -> pure $ errorResponse status400 $ ArgError "Need a digest date."
    Just _ -> withRequest reqData $ \links -> noContent <$ markSeen links
  (Digests, List) -> withPageParams reqData $ \pageParams -> do
    total <- countDigests
    digests <- digestCounts pageParams
    pure $ ok $ object ["digests" .= digests, "total" .= total, "params" .= pageParams]
  (Digests, Get) -> case reqData of
    Nothing -> digestResponse <$> getDigestForDate Nothing
    Just _ -> withRequest reqData $ \date -> digestResponse <$> getDigestForDate (Just date)
  (Echo, _) -> pure $ ok $ object ["request" .= show request]
  _ -> pure $ errorResponse status400 $ GeneralError "Invalid resource or action."
 where
  digestResponse = maybe (errorResponse status404 $ DatabaseError "No digest found.") (ok . toJSON)

-- REQUESTS

-- | Decode the request data, or respond with what is wrong with it.
withRequest :: (Applicative m, FromJSON a) => Maybe Value -> (a -> m ApiResponse) -> m ApiResponse
withRequest reqData handler = case fromJSON <$> reqData of
  Nothing -> pure $ badRequest "No request data found"
  Just (Error e) -> pure $ badRequest e
  Just (Success a) -> handler a
 where
  badRequest :: String -> ApiResponse
  badRequest msg = ApiResponse status400 $ Just $ object ["error" .= msg]

withPageParams :: (Applicative m) => Maybe Value -> (PageParams -> m ApiResponse) -> m ApiResponse
withPageParams Nothing handler = handler $ PageParams defaultPageLimit defaultOffset
withPageParams reqData handler = withRequest reqData handler

-- RESPONSES

ok :: Value -> ApiResponse
ok = ApiResponse status200 . Just

noContent :: ApiResponse
noContent = ApiResponse status204 Nothing

errorResponse :: Status -> AppError -> ApiResponse
errorResponse s e = ApiResponse s $ Just $ object ["error" .= appErrToObj e]

appErrToObj :: AppError -> ApiErrorObject
appErrToObj (GeneralError e) = ApiErrorObject "GeneralError" e
appErrToObj (FetchError e) = ApiErrorObject "FetchError" e
appErrToObj (DatabaseError e) = ApiErrorObject "DatabaseError" e
appErrToObj (FeedParseError e) = ApiErrorObject "FeedParseError" e
appErrToObj (ArgError e) = ApiErrorObject "ArgError" e
appErrToObj (DigestError e) = ApiErrorObject "DigestError" e
appErrToObj e = ApiErrorObject "Unknown" $ show e
