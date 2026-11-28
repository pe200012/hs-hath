import           APISpec             ( apiSpecs )

import           ConnectionLimitSpec ( connectionLimitSpecs )

import           Data.X509           ( CertificateChain(..) )
import           Data.X509.File      ( readSignedObject )

import           Dhall               ( embed, inject )
import qualified Dhall.Core          as Dhall

import           FileURISpec         ( fileURISpecs )

import           FilesystemSpec      ( filesystemSpecs )

import           FloodControlSpec    ( floodControlSpecs )

import           GallerySpec         ( gallerySpecs )

import           Hath.Config         ( CacheBackend(..)
                                     , ClientConfig(..)
                                     , R2Config(..)
                                     , defaultClientConfig
                                     , readClientConfig
                                     )
import           Hath.Server         ( needsRenewal )
import           Hath.Settings       ( HathSettings(..)
                                     , ImageProxy(..)
                                     , defaultHathSettings
                                     , imageProxy
                                     , maxConnections
                                     , parseSettings
                                     , settingNumber
                                     )
import           Hath.Stats          ( addDlBytes
                                     , addDownload
                                     , addUpload
                                     , incDlFile
                                     , incDlTask
                                     , incFetched
                                     , incServed
                                     , newStatsEnv
                                     , observeDuration
                                     , renderMetrics
                                     , trackConnection
                                     )

import           Integration         ( integrationSpecs )

import           LocateSpec          ( locateSpecs )

import           Polysemy            ( runM )
import           Polysemy.Reader     ( runReader )

import           ProtocolSpec        ( protocolSpecs )

import           R2Spec              ( r2Specs )

import           RangeSpec           ( rangeSpecs )

import           RPCSpec             ( rpcSpecs )

import           Relude              hiding ( runReader )

import           SQLiteSpec          ( sqliteSpecs )

import           Test.Hspec

main :: IO ()
main = hspec $ do
  fileURISpecs
  protocolSpecs
  apiSpecs
  floodControlSpecs
  connectionLimitSpecs
  locateSpecs
  rangeSpecs
  gallerySpecs
  settingsSpecs
  rpcSpecs
  configSpecs
  metricsSpecs
  integrationSpecs
  r2Specs
  filesystemSpecs
  sqliteSpecs
  certificateSpecs

settingsSpecs :: Spec
settingsSpecs = do
  describe "parseSettings" $ it "keeps what a refresh does not mention" $ do
    let login
          = parseSettings
            defaultHathSettings
            [ "port=443", "disklimit_bytes=1000", "rpc_server_ip=192.0.2.1;192.0.2.2" ]
        refreshed = parseSettings login [ "disklimit_bytes=2000" ]
    clientPort refreshed `shouldBe` 443
    diskLimitBytes refreshed `shouldBe` 2000
    rpcServerIPs refreshed `shouldBe` [ "192.0.2.1", "192.0.2.2" ]

  describe "static ranges" $ it "are counted from static_ranges, or as static_range_count says" $ do
    staticRangeCount (parseSettings defaultHathSettings [ "static_ranges=0a1b;2c3d;;bad" ])
      `shouldBe` 2
    staticRangeCount (parseSettings defaultHathSettings [ "static_range_count=25" ]) `shouldBe` 25

  describe "verify_cache" $ it "asks for a rescan too" $ do
    let verify = parseSettings defaultHathSettings [ "verify_cache=true" ]
    ( verifyCache verify, rescanCache verify ) `shouldBe` ( True, True )

  describe "imageProxy" $ do
    let proxy = imageProxy . parseSettings defaultHathSettings

    it "is none without a host" $ proxy [ "image_proxy_type=http", "image_proxy_port=3128" ]
      `shouldBe` Nothing

    it "is SOCKS on 1080 unless the settings say otherwise" $ do
      proxy [ "image_proxy_host=Proxy.example" ] `shouldBe` Just (SOCKSProxy "proxy.example" 1080)
      proxy [ "image_proxy_host=proxy.example", "image_proxy_type=HTTP" ]
        `shouldBe` Just (HTTPProxy "proxy.example" 8080)
      proxy [ "image_proxy_host=proxy.example", "image_proxy_port=9050" ]
        `shouldBe` Just (SOCKSProxy "proxy.example" 9050)

  describe "max_allowed_filesize"
    $ it "is taken from the settings"
    $ maxAllowedFileSize (parseSettings defaultHathSettings [ "max_allowed_filesize=1000" ])
    `shouldBe` 1000

  describe "maxConnections" $ do
    let withSettings = maxConnections . parseSettings defaultHathSettings

    it "is 20, and one more for every 10,000 bytes/s of the throttle, up to 500" $ do
      withSettings [ "throttle_bytes=0" ] `shouldBe` 20
      withSettings [ "throttle_bytes=1009999" ] `shouldBe` 120
      withSettings [ "throttle_bytes=100000000" ] `shouldBe` 500

    it "is what max_connections says, unless that is 0" $ do
      withSettings [ "throttle_bytes=1000000", "max_connections=900" ] `shouldBe` 900
      withSettings [ "throttle_bytes=1000000", "max_connections=0" ] `shouldBe` 120

  describe "settingNumber" $ do
    let stat = [ "min_client_build=176", "cur_client_build=181", "server_time=1763300000" ]

    it "reads server_time from a server_stat reply"
      $ settingNumber "server_time" stat `shouldBe` Just 1763300000

    it "is Nothing for a line that is missing or not a number" $ do
      settingNumber "server_time" [ "min_client_build=176" ] `shouldBe` Nothing
      settingNumber "server_time" [ "server_time=soon" ] `shouldBe` Nothing

certificateSpecs :: Spec
certificateSpecs = describe "needsRenewal" $ do
  -- warp-tls' test certificate expired at 2011-11-21 19:42:57 UTC
  let expiry      = 1321904577
      certificate = CertificateChain <$> readSignedObject "vendor/warp-tls-3.4.18/certificate.pem"

  it "keeps a certificate with a day or more left"
    $ certificate >>= (`shouldBe` False) . needsRenewal (expiry - 86400)

  it "replaces one with less" $ certificate >>= (`shouldBe` True) . needsRenewal (expiry - 86399)

  it "has nothing to serve without a certificate"
    $ needsRenewal 0 (CertificateChain []) `shouldBe` True

configSpecs :: Spec
configSpecs = describe "ClientConfig" $ do
  -- hath-bench writes its config this way
  it "reads back what ToDhall writes" $ do
    let config
          = defaultClientConfig
          { clientId     = "12345"
          , key          = "a \"quoted\" key"
          , cachePath    = "/tmp/hs-cache.db"
          , cacheBackend = CacheBackendR2
          , r2Config     = Just (R2Config "https://r2.example" "bucket")
          }
    readBack <- readClientConfig (Dhall.pretty (embed inject config))
    show @Text readBack `shouldBe` show config
  it "reads a client-login without the deprecated fields" $ do
    readBack <- readClientConfig
      "{ clientId = \"1\", key = \"k\", downloadDir = \"d\", cachePath = \"c\", cacheBackend = < CacheBackendSQLite | CacheBackendR2 | CacheBackendFilesystem >.CacheBackendFilesystem, r2Config = None { r2Endpoint : Text, r2Bucket : Text } }"
    show @Text readBack
      `shouldBe` show defaultClientConfig { clientId     = "1"
                                        , key          = "k"
                                        , downloadDir  = "d"
                                        , cachePath    = "c"
                                        , cacheBackend = CacheBackendFilesystem
                                        }

metricsSpecs :: Spec
metricsSpecs
  = describe "/metrics"
  $ it "renders every metric: names, HELP and TYPE lines, order, numbers, buckets"
  $ do
    stats <- newStatsEnv
    runM $ runReader stats $ do
      addUpload 1000
      addUpload 234
      addDownload 5678
      replicateM_ 3 incServed
      replicateM_ 2 incFetched
      incDlTask
      replicateM_ 4 incDlFile
      addDlBytes 987654321
    -- on a bound (le is inclusive), between bounds, past the last one
    mapM_ (observeDuration stats) [ 0.005, 0.3, 2.5, 75, 0.0001 ]
    -- one connection has come and gone, two are open
    trackConnection stats pass
    rendered <- trackConnection stats $ trackConnection stats $ renderMetrics stats 42
    rendered `shouldBe` golden
  where
    golden
      = unlines
        [ "# HELP hath_download_size_bytes_total Total bytes downloaded from galleries"
        , "# TYPE hath_download_size_bytes_total counter"
        , "hath_download_size_bytes_total 987654321"
        , "# HELP hath_download_file_count_total Total gallery files downloaded"
        , "# TYPE hath_download_file_count_total counter"
        , "hath_download_file_count_total 4"
        , "# HELP hath_download_task_count_total Total gallery download tasks"
        , "# TYPE hath_download_task_count_total counter"
        , "hath_download_task_count_total 1"
        , "# HELP hath_cache_received_total Total number of cache misses"
        , "# TYPE hath_cache_received_total counter"
        , "hath_cache_received_total 2"
        , "# HELP hath_cache_sent_total Total number of cache hits"
        , "# TYPE hath_cache_sent_total counter"
        , "hath_cache_sent_total 3"
        , "# HELP hath_cache_received_bytes_total Total bytes received into cache"
        , "# TYPE hath_cache_received_bytes_total counter"
        , "hath_cache_received_bytes_total 5678"
        , "# HELP hath_cache_sent_bytes_total Total bytes sent from cache"
        , "# TYPE hath_cache_sent_bytes_total counter"
        , "hath_cache_sent_bytes_total 1234"
        , "# HELP hath_uptime_seconds Server uptime in seconds"
        , "# TYPE hath_uptime_seconds gauge"
        , "hath_uptime_seconds 42"
        , "# HELP hath_active_connections Number of active connections"
        , "# TYPE hath_active_connections gauge"
        , "hath_active_connections 2"
        , "# HELP hath_request_duration_seconds Time from request to the last byte sent"
        , "# TYPE hath_request_duration_seconds histogram"
        , "hath_request_duration_seconds_bucket{le=\"0.005\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.01\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.025\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.05\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.1\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.25\"} 2"
        , "hath_request_duration_seconds_bucket{le=\"0.5\"} 3"
        , "hath_request_duration_seconds_bucket{le=\"1.0\"} 3"
        , "hath_request_duration_seconds_bucket{le=\"2.5\"} 4"
        , "hath_request_duration_seconds_bucket{le=\"5.0\"} 4"
        , "hath_request_duration_seconds_bucket{le=\"10.0\"} 4"
        , "hath_request_duration_seconds_bucket{le=\"30.0\"} 4"
        , "hath_request_duration_seconds_bucket{le=\"60.0\"} 4"
        , "hath_request_duration_seconds_bucket{le=\"+Inf\"} 5"
        , "hath_request_duration_seconds_sum 77.80510000000001"
        , "hath_request_duration_seconds_count 5"
        ]
