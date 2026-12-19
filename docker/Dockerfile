FROM debian:forky-20261123-slim

ENV APT_KEY_DONT_WARN_ON_DANGEROUS_USAGE=1 \
    DEBIAN_FRONTEND=noninteractive

RUN apt-get update && apt-get install -y --no-install-recommends \
    build-essential \
    chezscheme \
    clang-22 \
    cmake \
    cpanminus \
    curl \
    elixir \
    gcc-16 \
    gccgo-16 \
    gdc-16 \
    git \
    libblas-dev \
    libboost-dev \
    libcrypt-dev \
    libc++-22-dev \
    libc++abi-22-dev \
    libevent-dev \
    libgmp-dev \
    libicu-dev \
    libjq-dev \
    libjson-c-dev \
    libjson-glib-dev \
    liblapack-dev \
    liblapacke-dev \
    liblua5.5-dev \
    libncurses-dev \
    libncursesw6 \
    libnuma-dev \
    libomp-22-dev \
    libonig-dev \
    libopenblas-dev \
    libopenblas64-dev \
    libopenmpi-dev \
    libpython3-stdlib \
    libssl-dev \
    libtool \
    libtool-bin \
    libxml2-dev \
    libyajl-dev \
    libyaml-dev \
    libyyjson-dev \
    locales \
    locales-all \
    lua5.5 \
    opam \
    php \
    pipx \
    powercap-utils \
    python3 \
    python3-numpy \
    python3-pip \
    python3-ujson \
    tcl \
    tcllib \
    valac \
    vim \
    xz-utils \
    && rm -rf /var/lib/apt/lists/*

RUN update-alternatives --install /usr/bin/gcc gcc /usr/bin/gcc-16 10 \
    && update-alternatives --install /usr/bin/g++ g++ /usr/bin/g++-16 10 \
    && update-alternatives --install /usr/bin/gdc gdc /usr/bin/gdc-16 10 \
    && update-alternatives --install /usr/bin/gccgo gccgo /usr/bin/gccgo-16 10 \
    && update-alternatives --install /usr/bin/clang clang /usr/bin/clang-22 10 \
    && update-alternatives --install /usr/bin/clang++ clang++ /usr/bin/clang++-22 10 \
    && useradd -m dev

RUN mkdir /root/bin
WORKDIR /root/bin
SHELL ["/bin/bash", "-o", "pipefail", "-c"]
ENV PATH="/root/bin/:/root/.local/bin/:${PATH}" \
    JQ_LIB_DIR=/usr/lib/x86_64-linux-gnu/ \
    LC_ALL=en_US.UTF-8 \
    LANG=en_US.UTF-8 \
    LANGUAGE=en_US.UTF-8

RUN curl -fLo coursier https://github.com/coursier/launchers/raw/master/coursier \
    && chmod +x /root/bin/coursier

# https://www.idris-lang.org/pages/download.html
ARG IDRIS=0.8.0
RUN curl -L https://www.idris-lang.org/releases/idris2-$IDRIS.tgz | tar -xz
WORKDIR /root/bin/Idris2-$IDRIS
ENV PATH="/root/bin/idris2/bin:${PATH}"
ENV LD_LIBRARY_PATH="/root/bin/idris2/lib"
RUN PREFIX=/root/bin/idris2 make bootstrap SCHEME=chezscheme \
    && PREFIX=/root/bin/idris2 make install
WORKDIR /root/bin
RUN rm -rf Idris2-$IDRIS

# https://www.rust-lang.org/tools/install
ENV CARGO_HOME="/root/bin/.cargo" PATH="/root/bin/.cargo/bin:${PATH}"
RUN curl https://sh.rustup.rs | sh -s -- -y

# https://www.ruby-lang.org/en/downloads/
ARG RUBY=ruby-4.0.10
RUN curl https://cache.ruby-lang.org/pub/ruby/4.0/$RUBY.tar.gz | tar -xz
WORKDIR /root/bin/$RUBY
RUN CC=clang ./configure --prefix=/root/bin/ruby --enable-yjit && make -j && make install
ENV PATH="/root/bin/ruby/bin:${PATH}"
WORKDIR /root/bin
RUN rm -rf $RUBY

# https://github.com/MLton/mlton/releases
ARG MLTON=20241230
RUN curl -L \
    https://github.com/MLton/mlton/releases/download/on-$MLTON-release/mlton-$MLTON-1.amd64-linux.ubuntu-24.04_glibc2.39.tgz \
    | tar -xz
ENV PATH="/root/bin/mlton-$MLTON-1.amd64-linux.ubuntu-24.04_glibc2.39/bin/:${PATH}"

# https://pypy.org/download.html
ARG PYPY=pypy3.12-v8.0.1-linux64
RUN curl \
    https://downloads.python.org/pypy/$PYPY.tar.gz \
    | tar -xz \
    && rm /root/bin/$PYPY/bin/python*
ENV PATH="/root/bin/$PYPY/bin:${PATH}"

# https://www.scala-lang.org/download/
ARG SCALA=3.10.1
RUN curl -L \
    https://github.com/lampepfl/dotty/releases/download/$SCALA/scala3-$SCALA.tar.gz \
    | tar -xz
ENV PATH="/root/bin/scala3-$SCALA/bin/:${PATH}"

# https://jdk.java.net/
ARG JDK=27.0.1.1
RUN curl \
    https://download.java.net/java/GA/jdk27.0.1.1/c3a705caf5044be8aa0b09e62be69b20/4/GPL/openjdk-27.0.1.1_linux-x64_bin.tar.gz \
    | tar -xz
ENV PATH="/root/bin/jdk-$JDK/bin:${PATH}"

# https://github.com/oracle/truffleruby/releases
ARG TRUBY=40.0.0
# Native Standalone
RUN curl -L \
    https://github.com/oracle/truffleruby/releases/download/graal-$TRUBY/truffleruby-$TRUBY-linux-amd64.tar.gz \
    | tar -xz
RUN mv /root/bin/truffleruby-$TRUBY-linux-amd64 /root/bin/truffleruby-native \
    && /root/bin/truffleruby-native/lib/truffle/post_install_hook.sh \
    && ln -s /root/bin/truffleruby-native/bin/truffleruby /root/bin/truffleruby
# JVM Standalone
RUN curl -L \
    https://github.com/oracle/truffleruby/releases/download/graal-$TRUBY/truffleruby-jvm-$TRUBY-linux-amd64.tar.gz \
    | tar -xz
RUN mv /root/bin/truffleruby-jvm-$TRUBY-linux-amd64 /root/bin/truffleruby-jvm \
    && /root/bin/truffleruby-jvm/lib/truffle/post_install_hook.sh \
    && ln -s /root/bin/truffleruby-jvm/bin/truffleruby /root/bin/truffleruby-jvm-bin

# https://github.com/crystal-lang/crystal/releases
ARG CRYSTAL=crystal-1.22.3-1
RUN curl -L \
    https://github.com/crystal-lang/crystal/releases/download/1.22.3/$CRYSTAL-linux-x86_64.tar.gz \
    | tar -xz
ENV PATH="/root/bin/$CRYSTAL/bin:${PATH}"

# https://github.com/ldc-developers/ldc/releases
ARG LDC=ldc2-1.43.0-linux-x86_64
RUN curl -L \
    https://github.com/ldc-developers/ldc/releases/download/v1.43.0/$LDC.tar.xz \
    | tar -xJ
ENV PATH="/root/bin/$LDC/bin/:${PATH}"

# https://nim-lang.org/install_unix.html
ARG NIM=nim-2.4.2
RUN curl \
    https://nim-lang.org/download/$NIM-linux_x64.tar.xz \
    | tar -xJ
ENV PATH="/root/bin/$NIM/bin/:${PATH}"

# https://dlang.org/download.html
RUN curl \
    https://downloads.dlang.org/releases/2.x/2.114.0/dmd.2.114.0.linux.tar.xz \
    | tar -xJ
ENV PATH="/root/bin/dmd2/linux/bin64/:${PATH}"

# https://www.jruby.org/download
ARG JRUBY=10.1.3.0
RUN curl \
    https://repo1.maven.org/maven2/org/jruby/jruby-dist/$JRUBY/jruby-dist-$JRUBY-bin.tar.gz \
    | tar -xz \
    && ln -s /root/bin/jruby-$JRUBY/bin/jruby /root/bin/jruby

# https://julialang.org/downloads/manual-downloads/
ARG JULIA=julia-1.13.4
RUN curl \
    https://julialang-s3.julialang.org/bin/linux/x64/1.13/$JULIA-linux-x86_64.tar.gz \
    | tar -xz
ENV PATH="/root/bin/$JULIA/bin/:${PATH}"

# https://github.com/clojure/brew-install/releases
ARG CLOJURE=1.12.7.1681
RUN curl -L \
    https://github.com/clojure/brew-install/releases/download/$CLOJURE/linux-install.sh \
    | bash -s -- --prefix /root/

# https://www.swift.org/install/linux/debian/13/
ARG SWIFT=swift-6.4.3-RELEASE-debian13
RUN curl -L \
    https://download.swift.org/swift-6.4.3-release/debian13/swift-6.4.3-RELEASE/swift-6.4.3-RELEASE-debian13.tar.gz \
    | tar -xz \
    && ln -s /root/bin/$SWIFT/usr/bin/swift /root/bin/swift \
    && ln -s /root/bin/$SWIFT/usr/bin/swiftc /root/bin/swiftc \
    && ln -s /usr/lib/x86_64-linux-gnu/libxml2.so /root/bin/$SWIFT/usr/lib/libxml2.so.2
ENV LD_LIBRARY_PATH=/root/bin/$SWIFT/usr/lib/swift/linux:$LD_LIBRARY_PATH

ENV GHCUP_INSTALL_BASE_PREFIX="/root"
RUN curl --proto '=https' --tlsv1.2 -sSf https://get-ghcup.haskell.org \
    | BOOTSTRAP_HASKELL_NONINTERACTIVE="y" sh
ENV PATH="/root/.ghcup/bin/:${PATH}"

# https://github.com/dotnet/core/tree/main/release-notes
RUN mkdir dotnet && curl \
    https://builds.dotnet.microsoft.com/dotnet/Sdk/11.0.100/dotnet-sdk-11.0.100-linux-x64.tar.gz \
    | tar -xz -C dotnet
ENV PATH="/root/bin/dotnet:${PATH}"
ENV DOTNET_ROOT="/root/bin/dotnet"
ENV DOTNET_CLI_TELEMETRY_OPTOUT=1

# https://nodejs.org/en/download/current/
ARG NODE=v26.13.1
RUN curl \
    https://nodejs.org/dist/$NODE/node-$NODE-linux-x64.tar.xz \
    | tar -xJ
ENV PATH="/root/bin/node-$NODE-linux-x64/bin/:${PATH}"

# https://golang.org/dl/
RUN curl -L \
    https://go.dev/dl/go1.27.4.linux-amd64.tar.gz \
    | tar -xz
ENV PATH="/root/bin/go/bin/:${PATH}"

# https://ocaml.org/releases/
ARG OCAML=5.5.2
RUN opam init --disable-sandboxing -n --root=/root/bin/opam --compiler=ocaml-base-compiler.$OCAML
ENV PATH="/root/bin/opam/ocaml-base-compiler.$OCAML/bin/:${PATH}"

# https://kotlinlang.org/docs/command-line.html
ARG KOTLIN=2.4.21
RUN curl -LO \
    https://github.com/JetBrains/kotlin/releases/download/v$KOTLIN/kotlin-compiler-$KOTLIN.zip \
    && unzip kotlin-compiler-$KOTLIN.zip \
    && rm kotlin-compiler-$KOTLIN.zip
ENV PATH="/root/bin/kotlinc/bin/:${PATH}"

# https://download.racket-lang.org/
ARG RACKET=9.3
RUN curl -LO \
    https://download.racket-lang.org/installers/$RACKET/racket-$RACKET-x86_64-linux-cs.sh \
    && sh racket-$RACKET-x86_64-linux-cs.sh --unix-style --dest /root/ \
    && rm racket-$RACKET-x86_64-linux-cs.sh

# https://ziglang.org/download
ARG ZIG=zig-x86_64-linux-0.17.1
RUN curl \
    https://ziglang.org/download/0.17.1/$ZIG.tar.xz \
    | tar -xJ
ENV PATH="/root/bin/$ZIG/:${PATH}"

# Using more stable LuaJIT, used in Alpine and other distros
# https://github.com/openresty/luajit2/tags
RUN export VERSION=2.1-20261117 \
    && curl -L \
    https://github.com/openresty/luajit2/archive/refs/tags/v$VERSION.tar.gz \
    | tar -xz \
    && make -C luajit2-$VERSION -j \
    && make -C luajit2-$VERSION install PREFIX=/root/bin/luajit \
    && rm -rf luajit2-$VERSION
ENV PATH="/root/bin/luajit/bin:${PATH}"

# https://github.com/vlang/v/releases
ARG VLANG=0.5.2
RUN curl -LO \
    https://github.com/vlang/v/releases/download/$VLANG/v_linux.zip \
    && unzip -q v_linux.zip \
    && rm v_linux.zip
ENV PATH="/root/bin/v/:${PATH}"

# https://github.com/odin-lang/Odin/releases
ARG ODIN=2026-11a
RUN curl -L \
    https://github.com/odin-lang/Odin/releases/download/dev-$ODIN/odin-linux-amd64-dev-$ODIN.tar.gz \
    | tar -xz
# NOTE: the naming is inconsistent as resulting release archive name contains actual date
# So we may look into better ways to obtain packages, or use nightly directly
ENV PATH="/root/bin/odin-linux-amd64-nightly+2026-11-03/:${PATH}"

# https://github.com/c3lang/c3c/releases
ARG C3=0.8.6
RUN curl -L https://github.com/c3lang/c3c/releases/download/v$C3/c3-linux.tar.gz \
    | tar -xz
ENV PATH="/root/bin/c3/:${PATH}"

# https://github.com/anthropics/rattle
# There are no releases, so the compiler is bootstrapped from source, which
# takes four to six hours on 12 cores and needs 32 GiB of memory.
ARG RATTLE=3237c1496bb7566637d2bacf51c67d8c984d4e56
ARG BAZELISK=v1.31.0
RUN curl -L -o /root/bin/bazel \
    https://github.com/bazelbuild/bazelisk/releases/download/$BAZELISK/bazelisk-linux-amd64 \
    && chmod +x /root/bin/bazel
RUN git clone -q https://github.com/anthropics/rattle.git \
    && git -C rattle checkout -q $RATTLE \
    && (cd rattle/antt && rustup target add x86_64-unknown-linux-musl) \
    && cd rattle/rattle \
    && ./bootstrap.sh \
    && bazel build --output_groups=code \
    //library/core //library/os //library/access //library/heap \
    //library/global //library/alloc //library/std

# VSL main requires the simd module, which V 0.5.2 does not ship.
ARG VSL=v0.2.0-beta.1
RUN v install "https://github.com/vlang/vsl@$VSL"

# https://www.haskell.org/ghc/
ARG GHC_VER=9.12.4
RUN ghcup install ghc $GHC_VER && ghcup set ghc $GHC_VER

# Shared packages for all Haskell code
RUN cabal update \
    && cabal install network raw-strings-qq unix bytestring array --lib \
    && cabal install hlint
ENV GHC_PACKAGE_PATH="~/.cabal/store/ghc-${GHC_VER}/package.db:"

ARG SCRIPTS_VER=unknown
COPY *.rb ./

RUN ./versions.rb

ENTRYPOINT ["./run.rb"]

RUN cat /etc/os-release
