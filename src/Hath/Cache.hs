{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Cache effect interpreted by Filesystem, R2, and SQLite backends.
module Hath.Cache
  ( Cache(..)
  , CacheHit(..)
  , lookupFile
  , storeFile
  , deleteFile
  , CacheRunner(..)
  ) where

import           Colog          ( Message )
import           Colog.Polysemy ( Log )

import           Hath.Error     ( HathError )
import           Hath.FileURI   ( FileURI )

import           Polysemy
import           Polysemy.Error ( Error )

import           Relude

data CacheHit = InMemory !ByteString | Redirect !ByteString | LocalFile !FilePath
  deriving ( Eq, Show )

data Cache m a where
  LookupFile :: FileURI -> Cache m (Maybe CacheHit)
  StoreFile :: FileURI -> ByteString -> Cache m ()
  -- | Deleting a missing file is a no-op.
  DeleteFile :: FileURI -> Cache m ()

makeSem ''Cache

newtype CacheRunner
  = CacheRunner { runCacheWith :: forall r a. Members '[ Embed IO, Log Message, Error HathError ] r
                               => Sem (Cache : r) a
                               -> Sem r a
                }
