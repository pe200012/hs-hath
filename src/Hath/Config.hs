-- | The @client-login@ file: who we are and where the cache lives.
module Hath.Config
  ( ClientConfig(..)
  , ClientProxy(..)
  , CacheBackend(..)
  , R2Config(..)
  , defaultClientConfig
  , readClientConfig
  ) where

import           Dhall  ( FromDhall, ToDhall, auto, input )

import           Relude

-- | Dhall record schema: fields must not be removed or renamed.
data ClientConfig
  = ClientConfig
  { clientId     :: !Text
  , key          :: !Text
  , version      :: !Text
    -- ^ Unused; announced build is 'Hath.Protocol.clientBuild'.
  , proxy        :: !(Maybe ClientProxy)
    -- ^ Unused.
  , downloadDir  :: !Text
  , cachePath    :: !Text
    -- ^ Directory (Filesystem) or database file (SQLite); unused by R2.
  , cacheBackend :: !CacheBackend
  , r2Config     :: !(Maybe R2Config)
  , lruCacheSize :: !Int64
    -- ^ Unused.
  }
  deriving ( Show, Generic )

instance FromDhall ClientConfig

instance ToDhall ClientConfig

data ClientProxy = ClientProxy { host :: !Text, port :: !Integer, auth :: !(Maybe ( Text, Text )) }
  deriving ( Show, Generic )

instance FromDhall ClientProxy

instance ToDhall ClientProxy

data CacheBackend = CacheBackendSQLite | CacheBackendR2 | CacheBackendFilesystem
  deriving ( Show, Eq, Generic )

instance FromDhall CacheBackend

instance ToDhall CacheBackend

-- | Bucket location; credentials come from @R2_ACCESS_KEY@ and @R2_SECRET_KEY@.
data R2Config = R2Config { r2Endpoint :: !Text, r2Bucket :: !Text }
  deriving ( Show, Generic )

instance FromDhall R2Config

instance ToDhall R2Config

defaultClientConfig :: ClientConfig
defaultClientConfig
  = ClientConfig
  { clientId     = ""
  , key          = ""
  , version      = ""
  , proxy        = Nothing
  , downloadDir  = ""
  , cachePath    = ""
  , cacheBackend = CacheBackendSQLite
  , r2Config     = Nothing
  , lruCacheSize = 100 * 1024 * 1024
  }

readClientConfig :: Text -> IO ClientConfig
readClientConfig = input auto
