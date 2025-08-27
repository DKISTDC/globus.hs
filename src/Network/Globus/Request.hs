module Network.Globus.Request where

import Control.Monad (unless, when)
import Control.Monad.Catch (MonadCatch, MonadThrow, SomeException, catch, throwM)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecode, encode)
import Data.ByteString.Lazy (ByteString)
import Data.Tagged
import Data.Text.Encoding (encodeUtf8)
import Network.Globus.Types
import Network.HTTP.Client as Http
import Network.HTTP.Types


request :: (MonadThrow m, MonadCatch m) => Method -> Uri a -> [Header] -> RequestBody -> m Http.Request
request m (Tagged u) hs body = do
  req <- catch (Http.requestFromURI u) invalidUri
  pure $ req{method = m, requestHeaders = hs, requestBody = body}
 where
  invalidUri :: (MonadThrow m) => SomeException -> m a
  invalidUri e = throwM $ InvalidURI (show e) u


get :: (MonadThrow m, MonadCatch m) => Uri a -> [Header] -> m Http.Request
get u hs = request methodGet u hs ""


post :: (MonadThrow m, MonadCatch m, ToJSON b) => Uri a -> [Header] -> b -> m Http.Request
post u hs b = request methodPost u hs (RequestBodyLBS $ encode b)


sendJSON :: (MonadIO m, FromJSON a, MonadThrow m) => Manager -> Request -> m a
sendJSON mgr req = do
  res <- liftIO $ Http.httpLbs req mgr
  let body = responseBody res
  let status = responseStatus res

  when (status == unauthorized401) $ do
    throwM $ Unauthorized req body

  when (status == forbidden403) $ do
    throwM $ Forbidden req (errorDetails body) body

  unless (status == status200) $ do
    throwM $ ResponseBadStatus status req (errorDetails body) body

  case eitherDecode body of
    Left e -> throwM $ ResponseBadJSON req (show e) body
    Right a -> pure a
 where
  errorDetails :: ByteString -> ErrorDetails
  errorDetails body =
    case eitherDecode body of
      Left _ -> ErrorDetails mempty mempty mempty
      Right ed -> ed


oAuth2Bearer :: Token a -> Header
oAuth2Bearer (Tagged tok) = ("Authorization", "Bearer " <> encodeUtf8 tok)
