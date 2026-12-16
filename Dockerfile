# The test service (README, "Test service") in a container.

# GHC and cabal with the frozen dependencies; the dependencies are built
# before the sources are copied, so that a change of the sources reuses them.
# Without a target --only-dependencies leaves out the package's own library,
# which the program needs; cabal build, unlike cabal install, makes no
# source archive, which would need the tests too.
FROM haskell:9.10.3-slim-bookworm AS build
WORKDIR /src
COPY dc09.cabal cabal.project cabal.project.freeze ./
RUN cabal update && cabal build --disable-tests --only-dependencies
COPY app app
COPY src src
RUN cabal build --disable-tests exe:dc09 \
    && mkdir /out \
    && cp "$(cabal list-bin --disable-tests exe:dc09)" /out/dc09

FROM debian:bookworm-slim
RUN apt-get update \
    && apt-get install --yes --no-install-recommends libgmp10 libffi8 \
    && rm -rf /var/lib/apt/lists/*
COPY --from=build /out/dc09 /usr/local/bin/dc09
# The build fails here if the program needs a library the image lacks.
RUN ! ldd /usr/local/bin/dc09 | grep 'not found'
RUN useradd --system --no-create-home --shell /usr/sbin/nologin dc09
USER dc09
# The DC-09 port over TCP and UDP, and the page behind the proxy, on IPv4
# and IPv6.
EXPOSE 15000/tcp 15000/udp 8080/tcp
CMD ["dc09", "serve", "15000", "--web-host", "*", "--web-port", "8080", "--behind-proxy"]
