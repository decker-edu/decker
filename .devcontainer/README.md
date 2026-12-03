# Agent container

Claude Code, Codex and Gemini CLI run in a Linux container instead of on the
host. The container is the sandbox, the same for every agent vendor, so the
agents can run without permission prompts
(`agent claude --dangerously-skip-permissions`, `agent codex --yolo`).

Same scheme as `we1-ng/.devcontainer` and `graders/.devcontainer`, plus the
Haskell toolchain (GHC 9.8.4 for `lts-23.28`, stack and HLS from ghcup) and
the tools Decker shells out to (sassc, graphviz, gnuplot, plantuml, pdf2svg,
ffmpeg, xelatex/pdflatex, chromium as `chrome`, mermaid-cli, d2).

## Needs

-   **macOS:** OrbStack (or Docker Desktop).
-   **Linux:** Docker Engine with the Compose v2 plugin (`docker compose`), your
    user in the `docker` group (rootful Docker; rootless Docker and Podman map
    file ownership differently and are not supported), `bash`, `git`. A kernel
    with nftables or legacy iptables, i.e. any current distribution. An ssh
    agent (`$SSH_AUTH_SOCK`) with your GitHub key for git over ssh.

## Use

Put `agent` on your PATH once, for example
`ln -s "$PWD/.devcontainer/agent" ~/bin/agent`; it finds the project from the
current directory and hands over to that project's own copy of `agent`.

```sh
agent claude          # first start builds the image (texlive, GHC: a while)
agent codex
agent gemini
agent shell           # stack build, stack test, decker, git ...
agent log             # proxy log: which hosts were refused
agent restart         # after editing project-domains.txt
agent update          # newest Node, d2, mermaid-cli and agent CLIs
```

Log in once per vendor inside the container (`/login` in Claude Code,
`codex login --device-auth`, Gemini's login prints a URL). Logins live in the
volumes `agent-claude-config`, `agent-codex-config`, `agent-gemini-config` and
are shared by all projects.

`.stack-work`, `node_modules` and `~/.stack` are volumes: Linux builds stay in
the container, the host keeps its own. The first `stack build -j8` in the
container builds all dependencies (long); later ones are incremental. Run
`npm install` once in the container for mermaid's `node_modules`.

The dev server must listen on all interfaces to be reachable from the host:
`stack run -- decker --server --bind 0.0.0.0` is at <http://localhost:18890>.

## What the agent can reach

-   **Files:** this repo (read-write) and its sibling repos in `../` (read-only).
    Nothing else from the host: no home directory, no keychain, no Docker socket.
-   **Read-only inside the repo:** `.devcontainer/`, `.git/config`,
    `.git/hooks`, `.git/modules` (the submodules' git dirs, with their own
    config and hooks), `.claude/`. These are files the host executes or obeys
    later; a writable copy would let the agent escape or widen its own sandbox.
    Consequences: git commands that write `.git/config` (`git push -u`,
    `git remote add`) fail in the container, and so does anything that writes
    to a submodule (`git submodule update`, commits in `third-party/*`,
    `make upgrade-third-party`). Do those on the host.
-   **Network:** only the hosts in `agent-domains.txt` (agent vendors, baked into
    the image) and `project-domains.txt` (GitHub, Hackage, Casa, npm), through
    a proxy (HTTP, HTTPS, and ssh on port 22). Direct connections and DNS
    lookups are refused; `agent log` shows which hosts the proxy turned away.
    GitHub is allowed as a whole, so an agent can read from and (with your
    ssh key) push to any GitHub repo you can.
-   **ssh:** the host's ssh agent is forwarded (`compose.ssh.yaml`), so git over
    ssh to GitHub works. Private keys stay on the host, but the agent can use
    them for any allowed host, including pushing to GitHub.

Still reachable on purpose: the repo itself, including `chatty-key.json` and
untracked files in `private/`. Review what the agent changed before running
it on the host (`make`, `stack build`, `stack ghci` reads `.ghci`, decker), as
with any contributor's code.

## Files

| File | Purpose |
|---|---|
| `Dockerfile` | Debian, GHC/stack/HLS, Decker's external tools, Node, the agent CLIs |
| `compose.yaml` | mounts, volumes, proxy settings, port |
| `compose.ssh.yaml` | ssh agent and known_hosts; added by `agent` when there is an agent |
| `egress-init` | entrypoint: firewall rules, then the filtering proxy |
| `agent-domains.txt`, `project-domains.txt` | the allowlist |
| `ssh_config` | ssh through the proxy |
| `agent` | the wrapper |
| `devcontainer.json` | for IDEs; untested |
