# Builds a linux/amd64 `sungrowd` binary (pass --platform linux/amd64). Used by deploy.yml:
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

# lake links everything statically except glibc, against Lean's old glibc stubs (GLIBC_2.25 at
# most), so it runs on any newer glibc, and DNS uses the host's own NSS modules. A static glibc
# loads those too, and crashes (SIGFPE) when they are from another glibc version.
# The checks: nothing but glibc is dynamic, and run with no environment it exits 2 asking for
# SUNGROWD_WINET_HOST.
RUN lake build sungrowd \
 && strip -o /sungrowd-linux-amd64 .lake/build/bin/sungrowd \
 && ! ldd /sungrowd-linux-amd64 | grep -vE '^\s*(linux-vdso|/lib64/ld-linux-x86-64|lib(c|m|pthread|dl|rt)\.so)' \
 && { env -i /sungrowd-linux-amd64; test $? -eq 2; }

FROM scratch
COPY --from=build /sungrowd-linux-amd64 /sungrowd-linux-amd64
