module Network.Globus.Scope where

import Data.Aeson (FromJSON (..), withText)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Tagged
import Data.Text as T (Text, pack, toLower, unpack, unwords)
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char (char, string)


type Parser = Parsec Void Text


type Id a = Tagged a Text


data Id'
  = Submission
  | Request
  | Collection


data Scope
  = -- TODO: figure out all scopes and hard-code
    TransferAll [Id Collection]
  | Identity ScopeIdentity
  deriving (Show, Eq)


data ScopeIdentity
  = OpenId
  | Email
  | Profile
  deriving (Show, Eq)


transferAllPrefix :: Text
transferAllPrefix = "urn:globus:auth:scope:transfer.api.globus.org:all"


scopeText :: Scope -> Text
scopeText = \case
  TransferAll [] -> transferAllPrefix
  -- urn:globus:auth:scope:transfer.api.globus.org:all[*https://auth.globus.org/scopes/4718fe94-aafd-498a-8bae-6bd430bb50a0/data_access ...]
  TransferAll cols -> transferAllPrefix <> "[*" <> scopeCollectionsText cols <> "]"
  Identity i -> toLower $ pack $ show i


instance FromJSON Scope where
  parseJSON = withText "Scope" scope


scopeCollectionsText :: [Id Collection] -> Text
scopeCollectionsText cols = T.unwords $ dataAccessText <$> cols
 where
  dataAccessText :: Id Collection -> Text
  dataAccessText col = "https://auth.globus.org/scopes/" <> col.unTagged <> "/data_access"


scope :: (MonadFail m) => Text -> m Scope
scope t =
  case runParser parseScope "Scope" t of
    Left e -> fail $ "Could not parse scope: " <> unpack t <> "\n" <> errorBundlePretty e
    Right a -> pure a


scopes :: (MonadFail m) => Text -> m Scopes
scopes t =
  case runParser parseScopes "Scopes" t of
    Left e -> fail $ "Could not parse scopes: " <> unpack t <> "\n" <> errorBundlePretty e
    Right a -> pure a


parseScope :: Parser Scope
parseScope = try parseTransfersCollections <|> parseTransfersAll <|> (Identity <$> parseIdentity)
 where
  parseIdentity =
    (Email <$ string "email") <|> (Profile <$ string "profile") <|> (OpenId <$ string "openid")

  parseTransfersAll :: Parser Scope
  parseTransfersAll = do
    TransferAll [] <$ string transferAllPrefix

  parseTransfersCollections :: Parser Scope
  parseTransfersCollections = do
    _ <- string transferAllPrefix
    TransferAll <$> parseCollections

  parseCollections :: Parser [Id Collection]
  parseCollections = do
    _ <- string "[*"
    cols <- parseCollection `sepBy` char ' '
    _ <- string "]"
    pure cols

  parseCollection = Tagged <$> takeWhile1P (Just "data access scope") (\c -> c /= ' ' && c /= ']')


parseScopes :: Parser Scopes
parseScopes = do
  scs <- parseScope `sepBy` char ' '
  case scs of
    [] -> fail "Empty scopes"
    (s : ss) -> pure $ Scopes (s :| ss)


newtype Scopes = Scopes (NonEmpty Scope)
  deriving newtype (Show, Eq)


instance FromJSON Scopes where
  parseJSON = withText "Scopes" scopes
