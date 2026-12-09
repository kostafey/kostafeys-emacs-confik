```
 Kostafey's Emacs confik
 started from 08.08.2008, 22:45:25

    ___ _ __ ___   __ _  ___ ___
   / _ \ '_ ` _ \ / _` |/ __/ __|
  |  __/ | | | | | (_| | (__\__ \
 (_)___|_| |_| |_|\__,_|\___|___/

```

## Installation

Create `~/.emacs` with:

```elisp
;;; -*- lexical-binding: t -*-
(load "~/.emacs.d/init.el")
```

## Windows installation

The configuration calls a number of external programs. Most are looked up
on `PATH`; a few must sit at an exact location. Everything not marked
*required* is optional: the feature that uses it fails or stays off, and
the rest of Emacs works.

### Where `~` points

Inside Emacs `~` is `HOME`, which on Windows is `%APPDATA%` here
(`C:\Users\<user>\AppData\Roaming`), so this repository lives in
`%APPDATA%\.emacs.d`. Command line tools read `%USERPROFILE%` instead.
Paths below written with `~` are the Emacs ones:

- `~/.local/bin` (`%APPDATA%\.local\bin`) is appended to `exec-path`;
  `clojure-lsp` and `zls` are installed there.
- The Claude Code IDE lock files go to `%USERPROFILE%\.claude\ide` (or
  `%CLAUDE_CONFIG_DIR%\ide`), where the `claude` CLI looks for them.

On Windows `exec-path-from-shell` is not used: Emacs sees the `PATH` it was
started with. Restart Emacs after adding a program to `PATH`.

### Required

| Program | Location | Used by |
|---|---|---|
| Emacs 31 | any | tree-sitter and the libraries this config is written for |
| [Git for Windows](https://gitforwindows.org/) | `C:\Program Files\Git`, `cmd` and `usr\bin` on `PATH` | straight.el clones every package; Magit, vc, git-gutter, dirvish, eshell |
| GNU find from Git | exactly `C:\Program Files\Git\usr\bin\find.exe` | `find-program` (`project-conf.el`): `rgrep`, `find-dired`, `A` and `Q` in Dired. The system `FIND` is a text search tool. |
| GNU grep from Git | `C:\Program Files\Git\usr\bin` on `PATH` | `grep-program`, `rgrep`, `C-x p g`, `grep` in eshell |
| [ripgrep](https://github.com/BurntSushi/ripgrep) `rg` | `PATH` | `C-M-n` in a directory with no VC (it holds several repositories), `consult-ripgrep`, rg.el. `C-M-n` falls back to GNU find without it. |
| [fd](https://github.com/sharkdp/fd) | `PATH` | `C-c C-f` (`consult-fd`) finds a file by name; dirvish `dirvish-fd` |
| Network access | | straight.el bootstrap and package clones (https on Windows) |

### Native modules

These are DLLs loaded into Emacs. They are downloaded or built on demand
and kept out of `straight/build`, which is wiped on every rebuild.

| Module | Location | How to get it |
|---|---|---|
| fzf-native (fuzzy scoring for fussy) | `straight/build/fzf-native/bin/Windows/Release/` | Prebuilt in the package repository; nothing to do |
| magit-git2 (in-process git queries for Magit) | `~/.emacs.d/magit-git2/` | Downloaded on first Magit load, SHA-256 pinned; `M-x magit-git2-download-module` to retry, or `zig build -Dtarget=x86_64-windows-gnu` |
| ghostel (terminal) with ConPTY files | `~/.emacs.d/ghostel/` | Offered for download on first use (`ghostel-download-module`), or `M-x ghostel-module-compile` with Zig, built for `x86_64-windows-gnu` (the MSVC target needs a Windows SDK) |

### Build tools

| Program | Location | Used by |
|---|---|---|
| [MSYS2](https://www.msys2.org/) gcc | exactly `C:\msys64\mingw64\bin` (added to `exec-path` and `PATH`) | `treesit-install-language-grammar` compiles grammars with `cc`, `gcc` or `c99`; grammars go to `~/.emacs.d/tree-sitter/` |
| [Zig](https://ziglang.org/) | `PATH` | Zig mode, and building the ghostel and magit-git2 modules |
| curl | `PATH` (ships with Windows) | `k/clojure-lsp-install`, `k/zls-install` |
| tar | exactly `%SystemRoot%\System32\tar.exe` | Unpacks the zip files of those two commands; GNU tar from Git or MSYS2 cannot read zip |

### Search and navigation

| Program | Location | Used by |
|---|---|---|
| [GNU Global](https://www.gnu.org/software/global/) `global`, `gtags` | `PATH` (`scoop install global`) | gtags-mode xref and completion, `C-c G` builds the tags |

### Version control

| Program | Location | Used by |
|---|---|---|
| [Pijul](https://pijul.org/) | `PATH` | `pijul-conf.el` and the vendored `artifacts/pijul` mode. Pijul runs `emacsclient.exe` from the Emacs directory as its editor. |
| darcs | `PATH` | darcsum, in darcs trees |

### AI agents and LLM

| Program | Location | Used by |
|---|---|---|
| [Claude Code](https://claude.com/claude-code) `claude` | `PATH` | claude-code-ide (fork), `claude agents`, `claude attach` |
| Codex CLI `codex` | `PATH` | codex-ide; started through `cmd.exe /d /c` |
| `pi` | `PATH` | pi-ide |
| [llama.cpp](https://github.com/ggml-org/llama.cpp) server | `http://localhost:8012` | gptel, and the optional LLM tie-breaker of `ru-typo-conf.el`. Start commands are in the header of `custom/llm-conf.el`; models go to `~/.cache/huggingface/hub` or `%HF_HOME%\hub`. |

The agent integrations serve a local MCP endpoint
(`http://127.0.0.1:<port>/mcp/...`) and a WebSocket server on loopback.

### Languages

| Language | Programs (all on `PATH`) | Notes |
|---|---|---|
| Java | JDK `java`, Maven `mvn` | `jdecomp` reads CFR from `%HOMEDRIVE%%HOMEPATH%\.m2\repository\org\benf\cfr\0.139\cfr-0.139.jar`: `mvn dependency:get -Dartifact=org.benf:cfr:0.139`. `file` is optional. |
| Scala | `sbt`, `metals-emacs` | `coursier install metals-emacs` ([coursier](https://get-coursier.io/docs/cli-installation)) |
| Clojure | Leiningen `lein` or the clojure CLI, `clojure-lsp` | `M-x k/clojure-lsp-install` puts `clojure-lsp` into `~/.local/bin` |
| JavaScript, TypeScript, PHP | Node.js `node`, `npm`, `typescript-language-server`, `intelephense` | `M-x k/npm-language-servers-install` runs `npm install --global typescript-language-server typescript@6 intelephense` |
| Go | `go`, `gopls` | `go install golang.org/x/tools/gopls@latest` |
| Rust | `cargo`, `rustc`, `rustfmt` | `rustup component add rustfmt` |
| Zig | `zig`, `zls` | `M-x k/zls-install` downloads the `zls` matching `zig version` into `~/.local/bin`; development builds of Zig are refused |
| Fennel | `fennel` | |
| Org Babel | `python`, `perl`, `ruby`, a shell | Only for the blocks that use them |
| Graphviz | `dot` | graphviz-dot-mode preview |

On Windows shut eglot down before updating `clojure-lsp` or `zls`: a
running `.exe` cannot be overwritten.

### Databases

[ejc-sql](https://github.com/kostafey/ejc-sql) runs on the JVM through
CIDER and clomacs: it needs a JDK and Leiningen on `PATH`. JDBC drivers are
resolved into `~/.m2/repository`. clomacs serves HTTP on port 8090.
Connections are read from `custom/ejc-databases.el`, which is not in the
repository; `ejc-sql-conf` loads with `noerror`.

### Other

| Program or resource | Location | Used by |
|---|---|---|
| Edge or Chrome | exactly `C:\Program Files (x86)\Microsoft\Edge\Application\msedge.exe` or `C:\Program Files (x86)\Google\Chrome\Application\chrome.exe`; Chromium or Firefox on `PATH` | `browse-url` (`solutions/web-browse.el`), first one found |
| Docker CLI `docker` | `PATH` | docker.el |
| [mermaid-ascii](https://github.com/AlexanderGrooff/mermaid-ascii) | `PATH` | `C-c m` renders Mermaid as text: `go install github.com/AlexanderGrooff/mermaid-ascii@latest` |
| PuTTY `plink` | `PATH` | TRAMP default method on Windows |
| JetBrains Mono | installed font | Default face; Consolas is used without it |
| Segoe UI Symbol, Segoe UI Emoji | installed fonts (ship with Windows) | Symbols and emoji missing from the default font |
| Word lists | `~/.emacs.d/dict/en.txt`, `ru.txt` | Completion in prose and `ru-typo-conf`; `M-x k/dict-download` fetches them. No spell checker program is used. |
| `NOTES_DIR` environment variable | | `k/notes` (`solutions/notes.el`) |
| Google Translate | web service | google-translate |
