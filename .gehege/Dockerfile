# Taken over from .devcontainer/Dockerfile by `gehege init`: the steps
# gehege has no preset for. Check them before the first build. They run
# as root after the toolchain and agent installs; the user is `dev`.

ARG GHC_VERSION="9.8.4"

# Decker calls the browser `chrome` on Linux. Without user namespaces (Docker's
# seccomp profile, no-new-privileges) Chromium's own sandbox can't start; the
# container is the sandbox.
RUN ln -s /usr/bin/chromium /usr/local/bin/chrome \
  && echo 'export CHROMIUM_FLAGS="$CHROMIUM_FLAGS --no-sandbox"' > /etc/chromium.d/agent-no-sandbox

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

# mermaid-cli (`mmdc`), on Debian's chromium instead of puppeteer's download.
ENV PUPPETEER_SKIP_DOWNLOAD=true \
    PUPPETEER_EXECUTABLE_PATH=/usr/bin/chromium

USER root

