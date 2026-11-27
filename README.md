# hs-hath

A [Hentai@Home](https://ehwiki.org/wiki/Hentai@Home) client written in Haskell, also on [Hackage](https://hackage.haskell.org/package/hs-hath).

Supports local disk, SQLite, and S3-compatible (e.g. Cloudflare R2) cache backends, Dhall configuration, and Prometheus metrics at `/metrics`.

## Getting started

Prebuilt binaries for static Linux (`amd64`, `arm64`) and Windows (`x64`) are available on [GitHub Releases](https://github.com/pe200012/hs-hath/releases). If you use one, skip step 1 below. On Windows, stop the client with Ctrl+C so it notifies the server; closing the console window terminates it immediately.

### Prerequisites

* [Stack](https://docs.haskellstack.org/)
* SQLite 3
* `openssl` (only for the test suite and `hath-bench`)

### Installation

1. Build:
   ```sh
   stack build
   ```
2. Copy `client-login.example` to `client-login` and fill in your credentials and paths:
   ```sh
   cp client-login.example client-login
   ```
   ```dhall
   in  ClientConfig::{
       , clientId = "<YOURID>"
       , key = "<YOURKEY>"
       , version = "176"
       , downloadDir = "./download"
       , cachePath = "./cache"
       , cacheBackend = CacheBackend.CacheBackendFilesystem
       , r2Config = None R2Config
       }
   ```
   `version`, `proxy`, and `lruCacheSize` are ignored. `cacheBackend` accepts:

   * `CacheBackendFilesystem`: stores files as `<cachePath>/xxxx/<file id>` and serves them directly from disk, evicting the least recently served files to stay under the H@H disk limit. A clean shutdown saves the cache totals to `<cachePath>/hs-hath.state`, so the next start skips the scan. A file last served over a week ago has its SHA-1 checked before it is served again.
   * `CacheBackendSQLite`: stores files in the SQLite database at `cachePath`. No eviction; verifies all hashes on startup unless `--skip-startup-verify` is passed.
   * `CacheBackendR2`: sets `r2Config = Some { r2Endpoint = "https://<account id>.r2.cloudflarestorage.com", r2Bucket = "<bucket>" }` with `R2_ACCESS_KEY` and `R2_SECRET_KEY` in the environment. Serves hits via presigned redirects; no eviction.

## Usage

```sh
stack exec hs-hath
```

Reads `./client-login` by default (`-c FILE` to override). Run `hs-hath --help` for all options.

Set `HATH_METRICS_TOKEN` (e.g. `openssl rand -hex 32`) to enable `/metrics` and `/admin/settings` with `Authorization: Bearer <token>`. Both endpoints return 404 when unset.

```yaml
scrape_configs:
  - job_name: hath
    scheme: https
    authorization:
      credentials: <token>
    static_configs:
      - targets: ["<host>:<port>"]
```

## Docker

Multi-arch images (`linux/amd64`, `linux/arm64`) are published to `ghcr.io/pe200012/hs-hath`. Run with [`compose.yaml`](compose.yaml):

```sh
mkdir cache download
cp client-login.example client-login   # set clientId and key
echo HATH_PORT=443 > .env              # port from your H@H settings page
docker compose up -d
```

For `docker run`, pass `-p <port>:<port>`, `--stop-timeout 45` (graceful shutdown takes up to 30s), and `-u <uid>:<gid>` matching the host files (default uid is `65532`).

Local builds: `docker build .` builds the image; `docker build --target binaries --output dist .` extracts the static binary into `dist/`.

## Notes

* Memory usage: expect ~200 MiB RAM on average.
* S3 / Cloudflare R2: the store must return `ETag`, `Content-Length`, and `Last-Modified`; a missing `ETag` fails cache writes.
* Reverse proxy: pass `--trust-proxy-headers` to read client IPs from `X-Forwarded-For` when the proxy is on a loopback or private address. Flood control tracks end-user IPs and `/servercmd/` is restricted to RPC servers. The connection limit checks the TCP peer address and exempts local peers, so it does not apply behind a local proxy.
* Tunnels (rathole, frp, port forwarding that rewrites source IP): every connection arrives from a local address, so flood control and connection limits do not apply and `/servercmd/` is authenticated by key alone. Rate-limit at the tunnel ingress.
* Startup: `hs-hath` exits if `client_start` fails with another client connected or client ID in use. On other errors (e.g. `FAIL_CONNECT_TEST`), it stays running without announcing itself so the port can be tested. Certificates with less than 24h remaining are rejected at startup.
* Restarts: a failed login exits after 5 s, or after 15 min on `FAIL_STARTUP_LOOP`. A lost session (`FAIL_NOT_LOGGED_IN`) exits with status 1, for a supervisor to log in again.
* Cache checks, as in the official client: `hs-hath` refuses to start with an empty Filesystem or SQLite cache while more than 20 static ranges are assigned. The Filesystem backend also refuses a disk that cannot hold the cache size set on the H@H settings page, stops caching while less than `diskremaining_bytes` (at least 100 MiB) would be left free, and checks every file at start on `verify_cache` unless `--skip-startup-verify` is passed.
* Image proxy: the proxy set on the H@H settings page (SOCKS or HTTP) is used for cache misses, proxy tests, and retried gallery downloads.
* Galleries: saved under `<downloadDir>/<title> [<gid>]` (or `[<gid>-<xres>x]` when resized), with `galleryinfo.txt` written once all files complete.

## License

GPL-3.0. See [`LICENSE`](LICENSE).
