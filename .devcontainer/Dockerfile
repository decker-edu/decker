# Container for coding agents (Claude Code, Codex, Gemini CLI) on this repo,
# and for developing Decker in general. The container is the sandbox: agents
# see only the mounted repo, reach the network only through a domain
# allowlist (see egress-init), and keep their logins in named volumes. Build
# and run it through `.devcontainer/agent`.
#
# Same sandbox as we1-ng/.devcontainer and graders/.devcontainer, plus the
# Haskell toolchain (GHC 9.8.4 for stack resolver lts-23.28, stack, HLS) and
# the native tools Decker shells out to (see external-tools in
# resource/decker/template/default.yaml).
FROM debian:trixie-slim

# GHC that matches the stack resolver in stack.yaml.
ARG GHC_VERSION=9.8.4
# Node major for mermaid-cli and the npm-installed agent CLIs.
ARG NODE_MAJOR=26
# Which agent CLIs to install (any of: claude codex gemini).
ARG AGENTS="claude codex gemini"
# The agent user's ids. `agent` passes the host user's on native Linux Docker,
# so files it writes in the bind-mounted repo belong to that user. Under
# OrbStack / Docker Desktop, ownership is mapped and 1000 is fine.
ARG DEV_UID=1000
ARG DEV_GID=1000
# `agent update` sets this to the current time, so the layers below it are
# rebuilt with the newest Node, d2, mermaid-cli and agent CLIs.
ARG REFRESH=0

ENV LANG=C.UTF-8 DEBIAN_FRONTEND=noninteractive

# Build deps of GHC and Decker's Haskell dependencies; Decker's external tools
#   sassc, graphviz (dot), gnuplot, plantuml, pdf2svg, ffmpeg, rsync,
#   xelatex (PDF pages/handouts), pdflatex + fonts/packages of pandoc's
#   LaTeX template, chromium (`chrome`, and the browser behind mermaid-cli);
# and the sandbox's own plumbing.
RUN apt-get update && apt-get install -y --no-install-recommends \
      build-essential pkg-config libffi-dev libgmp-dev libncurses-dev zlib1g-dev libbz2-dev \
      sassc graphviz gnuplot-nox plantuml pdf2svg ffmpeg \
      texlive-xetex texlive-latex-recommended texlive-latex-extra texlive-fonts-recommended lmodern \
      chromium fonts-dejavu-core \
      ca-certificates curl jq less procps unzip xz-utils zip ripgrep \
      git make rsync openssh-client netcat-openbsd \
      iptables tinyproxy \
  && rm -rf /var/lib/apt/lists/*

# Decker calls the browser `chrome` on Linux. Without user namespaces (Docker's
# seccomp profile, no-new-privileges) Chromium's own sandbox can't start; the
# container is the sandbox.
RUN ln -s /usr/bin/chromium /usr/local/bin/chrome \
  && echo 'export CHROMIUM_FLAGS="$CHROMIUM_FLAGS --no-sandbox"' > /etc/chromium.d/agent-no-sandbox

RUN groupadd --non-unique --gid "$DEV_GID" dev \
  && useradd --create-home --shell /bin/bash --non-unique --uid "$DEV_UID" --gid "$DEV_GID" dev \
  && install -d -o dev -g dev /home/dev/.claude /home/dev/.codex /home/dev/.gemini /home/dev/.ssh \
       /home/dev/.stack

# GHC, cabal, stack and HLS from ghcup, in the agent user's home. stack uses
# that GHC (system-ghc) instead of downloading its own, so the build and HLS
# use the same compiler. Global stack config in /etc, because ~/.stack is a
# volume (compose.yaml).
USER dev
RUN curl --proto '=https' --tlsv1.2 -fsSL https://get-ghcup.haskell.org \
    | BOOTSTRAP_HASKELL_NONINTERACTIVE=1 \
      BOOTSTRAP_HASKELL_GHC_VERSION="$GHC_VERSION" \
      BOOTSTRAP_HASKELL_INSTALL_STACK=1 \
      BOOTSTRAP_HASKELL_INSTALL_HLS=1 \
      BOOTSTRAP_HASKELL_INSTALL_NO_STACK_HOOK=1 \
      sh \
  && /home/dev/.ghcup/bin/ghcup gc --cache --tmpdirs
USER root
RUN mkdir -p /etc/stack && printf 'system-ghc: true\ninstall-ghc: false\n' > /etc/stack/config.yaml

# Every ssh connection (git over ssh) goes through the filtering proxy.
COPY ssh_config /etc/ssh/ssh_config.d/50-agent-proxy.conf
COPY agent-domains.txt /etc/agent/agent-domains.txt
COPY egress-init /usr/local/sbin/egress-init

# Node from nodejs.org: Debian's is too old for NODE_USE_ENV_PROXY, so Node
# tools wouldn't use the proxy.
RUN set -eu; echo "refresh ${REFRESH}" >/dev/null; \
    case "$(dpkg --print-architecture)" in arm64) arch=arm64 ;; amd64) arch=x64 ;; esac; \
    base="https://nodejs.org/dist/latest-v${NODE_MAJOR}.x"; \
    file=$(curl -fsSL "$base/SHASUMS256.txt" | awk -v a="linux-$arch.tar.xz" '$2 ~ a"$" {print $2}'); \
    test -n "$file" || { echo "node: no linux-$arch build in $base" >&2; exit 1; }; \
    curl -fsSLO "$base/$file"; \
    curl -fsSL "$base/SHASUMS256.txt" | grep " $file\$" | sha256sum -c -; \
    tar -xJf "$file" -C /usr/local --strip-components=1 --no-same-owner; rm "$file"

# d2 (diagram renderer), not packaged for Debian.
RUN set -eu; echo "refresh ${REFRESH}" >/dev/null; \
    arch=$(dpkg --print-architecture); \
    url=$(curl -fsSL https://api.github.com/repos/terrastruct/d2/releases/latest \
      | jq -r --arg a "linux-$arch.tar.gz" '.assets[] | select(.name | endswith($a)) | .browser_download_url' | head -n1); \
    test -n "$url" || { echo "d2: no linux-$arch build" >&2; exit 1; }; \
    mkdir /tmp/d2 && curl -fsSL "$url" | tar -xz -C /tmp/d2 --strip-components=1; \
    install -m 755 /tmp/d2/bin/d2 /usr/local/bin/d2; rm -rf /tmp/d2

# mermaid-cli (`mmdc`), on Debian's chromium instead of puppeteer's download.
ENV PUPPETEER_SKIP_DOWNLOAD=true \
    PUPPETEER_EXECUTABLE_PATH=/usr/bin/chromium

# Agent CLIs. Claude Code's own updater is off (DISABLE_AUTOUPDATER in
# compose.yaml): updates come from `agent update`, like everything else here.
RUN set -eu; echo "refresh ${REFRESH}" >/dev/null; \
    case " $AGENTS " in *" claude "*) su dev -c 'curl -fsSL https://claude.ai/install.sh | bash' ;; esac; \
    pkgs="@mermaid-js/mermaid-cli"; \
    case " $AGENTS " in *" codex "*) pkgs="$pkgs @openai/codex" ;; esac; \
    case " $AGENTS " in *" gemini "*) pkgs="$pkgs @google/gemini-cli" ;; esac; \
    npm install -g --no-fund --no-audit $pkgs; \
    npm cache clean --force

ENV PATH=/home/dev/.local/bin:/home/dev/.ghcup/bin:$PATH
ENTRYPOINT ["/usr/local/sbin/egress-init"]
