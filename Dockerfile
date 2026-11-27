# syntax=docker/dockerfile:1

# musl avoids glibc NSS at runtime; GMP (not int-native) keeps TLS RSA fast
FROM docker.io/benz0li/ghc-musl:9.12.2@sha256:024453a75c9e40c61252b5d54ffdb121a1cbb7678b39fe726cf3450ab357c3df AS build
WORKDIR /src

COPY package.yaml stack-release.yaml ./
COPY vendor vendor
RUN stack build --stack-yaml stack-release.yaml --system-ghc --no-install-ghc --only-dependencies hs-hath:exe:hs-hath

COPY . .
COPY <<"EOF" /etc/stack/config.yaml
configure-options:
  $locals:
    - --enable-executable-static
EOF
ARG HATH_BUILD_COMMIT
RUN stack install --stack-yaml stack-release.yaml --system-ghc --no-install-ghc --local-bin-path /out \
      hs-hath:exe:hs-hath \
 && strip /out/hs-hath \
 && if readelf -l /out/hs-hath | grep -q INTERP; then echo "hs-hath is linked dynamically" >&2; exit 1; fi \
 && cp LICENSE /out/ \
 && mkdir -p /hath/cache /hath/download

FROM scratch AS binaries
COPY --from=build /out/ /

FROM gcr.io/distroless/static-debian13:nonroot@sha256:8ce6dd87e9823c5b48dcfb2c8604714ccb351ce59607327bcc4957448da279b5
COPY --from=build /out/hs-hath /usr/local/bin/
COPY --from=build /out/LICENSE /usr/share/doc/hs-hath/LICENSE
COPY --from=build --chown=65532:65532 /hath /hath
# silence Dhall cache warnings on read-only rootfs
ENV XDG_CACHE_HOME=/tmp
WORKDIR /hath
ENTRYPOINT ["hs-hath"]
