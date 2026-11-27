{-# LANGUAGE TemplateHaskell #-}

-- | Build commit and timestamp embedded at compile time.
module Hath.Version ( versionInfo ) where

import           Control.Exception   ( catch )

import qualified Data.Text           as T
import           Data.Time.Clock     ( getCurrentTime )
import           Data.Time.Format    ( defaultTimeLocale, formatTime )

import           Language.Haskell.TH ( runIO, stringE )

import           Relude

import           System.Process      ( readProcess )

versionInfo :: Text
versionInfo
  = unlines
    [ "hs-hath " <> commit <> " (" <> date <> ")"
    , "Build Commit: " <> commit
    , "Build Date:   " <> date
    ]
  where
    commit :: Text
    commit
      = T.strip
        $( runIO
          (lookupEnv "HATH_BUILD_COMMIT"
           >>= maybe
             (readProcess "git" [ "rev-parse", "--short=7", "HEAD" ] "" `catch` \(_ :: SomeException)
              -> pure "unknown")
             pure
           . mfilter (not . null))
        >>= stringE
        )

    date :: Text
    date
      = $( runIO (formatTime defaultTimeLocale "%Y-%m-%d %H:%M:%S UTC" <$> getCurrentTime)
        >>= stringE
        )
