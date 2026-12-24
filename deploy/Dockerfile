# Builds a static linux/amd64 `sungrowd` binary (pass --platform linux/amd64). Used by deploy.yml:
#
#   docker build --platform linux/amd64 -f deploy/Dockerfile --output type=local,dest=build .
#
# The context is the repository root (see Dockerfile.dockerignore). The result is
# build/sungrowd-linux-amd64.

FROM debian:trixie AS build

# gcc: leansqlite compiles SQLite's C source with the system `cc`. libssl-dev: the HTTP client's TLS
# (sc-tls-lean) compiles against OpenSSL's headers. It links the static OpenSSL 3.6 that ships in
# Lean's toolchain (lib/libssl.a, first on the link path), not Debian's: OpenSSL 3 keeps its ABI
# within 3.x, so older headers are fine, but sc-tls needs at least 3.5 (trixie has 3.5). That
# OpenSSL's CA path is a /nix/store directory, so the daemon needs SSL_CERT_FILE at run time (see
# sungrowd-lean.service).
RUN apt-get update \
 && apt-get install -y --no-install-recommends ca-certificates curl git gcc libc6-dev libssl-dev \
 && rm -rf /var/lib/apt/lists/*

# elan, with only the toolchain this repository pins.
ENV ELAN_HOME=/opt/elan PATH=/opt/elan/bin:$PATH
COPY lean-toolchain /src/lean-toolchain
RUN curl -sSfL https://raw.githubusercontent.com/leanprover/elan/master/elan-init.sh \
      | sh -s -- -y --no-modify-path --default-toolchain "$(cat /src/lean-toolchain)"

WORKDIR /src

COPY . .

# lake links against Lean's shared glibc stubs; relink statically (see static-relink.sh).
# `! ldd` fails the build if the result is still dynamically linked. Running the binary with
# no environment checks it starts: it exits 2 asking for SUNGROWD_WINET_HOST.
RUN lake build sungrowd \
 && deploy/static-relink.sh .lake/build/bin/sungrowd.rsp /sungrowd-linux-amd64 \
 && ! ldd /sungrowd-linux-amd64 \
 && { env -i /sungrowd-linux-amd64; test $? -eq 2; }

FROM scratch
COPY --from=build /sungrowd-linux-amd64 /sungrowd-linux-amd64
