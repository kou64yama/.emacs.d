# Emacs Configuration

A personal, modern Emacs configuration featuring Catppuccin themes, lightweight completion (Vertico, Orderless, Marginalia, Consult, Corfu), built-in LSP (Eglot), and comprehensive Git tooling (Magit, Forge).

## Requirements

- Emacs 31 or later (relies on built-in `use-package`, `eglot`, `sqlite`)
- Git on `exec-path` (for Magit and version-control features)
- Optional: [SF Mono](https://developer.apple.com/fonts/) for the default and fixed-pitch faces in graphical frames
- Optional: [Nerd Fonts](https://www.nerdfonts.com/) for icon glyphs, including `Symbols Nerd Font Mono` for terminal programs (e.g. `brew install --cask font-symbols-only-nerd-font`)
- Internet connection on first launch to download packages (unpinned versions from MELPA / ELPA)
- Optional: Homebrew's `ca-certificates` formula (`brew install ca-certificates`) supplies the CA bundle for Emacs GnuTLS connections.
- [age](https://github.com/FiloSottile/age) 1.0 or later on `exec-path` for encrypted authentication (for example, `brew install age` on macOS). The `age` Emacs package is installed from MELPA.
- Optional: [ripgrep](https://github.com/BurntSushi/ripgrep) on `exec-path` for `consult-ripgrep`, and [Pandoc](https://pandoc.org/) for Markdown export and preview.

## Setup

1. If `~/.emacs.d` already exists, back up any files you need to keep.
2. Place this repository at `~/.emacs.d`. (Back up `~/.emacs` or `~/.emacs.el` if present, as Emacs prioritizes them).
3. Create an age identity and recipient before using authentication:

   ```sh
   mkdir -p ~/.config/age
   chmod 700 ~/.config/age
   age-keygen -o ~/.config/age/identity.txt
   age-keygen -y ~/.config/age/identity.txt > ~/.config/age/recipients.txt
   chmod 600 ~/.config/age/identity.txt
   ```

   Keep a secure backup of the identity: it is an unencrypted private key and anyone who can read it can decrypt the stores. Do not overwrite an existing identity. If migrating from an earlier configuration, move the existing `identity.txt` and `recipients.txt` from the Emacs configuration directory's `age/` subdirectory to `~/.config/age/` instead of generating a new key.
4. Start Emacs. `use-package` will download and compile missing packages automatically.

To migrate existing authentication, open `~/.authinfo.gpg` in Emacs, copy its contents into `~/.authinfo.age`, and save. This preserves Forge entries. Disable auto-save and backups for the plaintext buffer while copying. Keep the original until the new file and Forge access have been verified. If migrating from an earlier version of this configuration, move `~/.emacs.d/authinfo.age` to `~/.authinfo.age` instead. The configured `auth-sources` uses only the age file; other auth sources must be migrated too.

If package installation fails, run `M-x package-refresh-contents` and restart Emacs.

Emacs adds Homebrew's CA bundle to the existing GnuTLS trust stores when `brew` and its readable `etc/ca-certificates/cert.pem` are available. It looks for `brew` on `exec-path` and in the standard macOS Apple Silicon and Intel Homebrew locations. If either is unavailable, Emacs retains its existing trust stores.

> [!NOTE]
> On macOS 27, early startup sets `MACOSX_DEPLOYMENT_TARGET` to `27.0` if unset to work around a native-compilation issue in affected libgccjit builds. An existing value is respected and inherited by subprocesses.

## Features & Configuration

### Appearance & Display
- **Theme**: [Catppuccin](https://github.com/catppuccin/emacs) with automatic flavor switching via the local `my-os-appearance` package (`lisp/my-os-appearance.el`). `my-os-appearance` detects OS appearance changes and calls registered functions in `my-os-appearance-change-functions`. The Catppuccin handler applies `mocha` for dark appearance and `latte` for light appearance, with `my-os-appearance-fallback` (`dark` by default) when appearance cannot be detected. On macOS it uses native appearance notifications when available and falls back to focus-change checks and a 30-second idle poll for terminal sessions. Themes are global to an Emacs process, so GUI and terminal frames in the same process cannot have independent themes.
- **Mode Line**: [doom-modeline](https://github.com/seagle0128/doom-modeline) without external icon font requirements.
- **Icons**: [all-the-icons](https://github.com/domtronn/all-the-icons.el) configured with [all-the-icons-nerd-fonts](https://github.com/mohkale/all-the-icons-nerd-fonts) (`all-the-icons-nerd-fonts-prefer`) to render icon glyphs using Nerd Fonts.
- **Typography**: Graphical frames use SF Mono at 14pt for the default and fixed-pitch faces, Avenir Next for variable-pitch text, and Hiragino Sans for Japanese text, when those fonts are available. Otherwise the existing font settings are retained. Terminal frames retain the emulator's font.
- **Frame Size**: The size of the last graphical frame is saved on exit to `~/.emacs.d/frame-size.el` and restored before the initial frame is drawn on the next start. Terminal frames, child frames, and fullscreen or maximized frames are ignored, so the last normal size is kept when Emacs exits fullscreen.
- **Visual Aids**: Line numbers in programming/text buffers, matching parenthesis highlighting (`show-paren-mode`), current line highlighting (`global-hl-line-mode`), and nested delimiter coloring ([rainbow-delimiters](https://github.com/Fanael/rainbow-delimiters)).
- **Focused Writing**: [Olivetti](https://github.com/rnkn/olivetti) centers the text area in Markdown and Org buffers and hides line numbers while active. Toggle it in the current buffer with `M-x olivetti-mode`; the previous line-number setting is restored when it is disabled.
- **Mixed-pitch Text**: [mixed-pitch](https://github.com/jdtsmith/mixed-pitch) uses Avenir Next for prose in Markdown and Org buffers when available, falling back to the environment's variable-pitch font otherwise. Suitable elements remain fixed-pitch. Toggle it in the current buffer with `M-x mixed-pitch-mode`. Terminal frames use the terminal's font.

### Minibuffer & Completion
- **Vertical Minibuffer**: [Vertico](https://github.com/minad/vertico) displays candidates vertically.
- **Flexible Matching**: [Orderless](https://github.com/oantolin/orderless) filters candidates by multiple space-separated patterns. File names use `partial-completion`.
- **Annotations**: [Marginalia](https://github.com/minad/marginalia) displays candidate types, file sizes, and docstrings.
- **Search & Navigation**: [Consult](https://github.com/minad/consult) provides enhanced buffer switching, line search, `ripgrep`/`find`, imenu jump, and Xref integration.
- **Context Actions**: [Embark](https://github.com/oantolin/embark) and [Embark Consult](https://github.com/oantolin/embark) act on candidates or targets at point.
- **In-Buffer Completion**: [Corfu](https://github.com/minad/corfu) provides lightweight popup completion with documentation popups and candidate history.
- **Completion Backends**: [Cape](https://github.com/minad/cape) adds file paths and dabbrev buffer words to Corfu.
- **Completion Icons**: [nerd-icons-completion](https://github.com/rainstormstudio/nerd-icons-completion) renders Nerd Font file-type icons next to candidates in the minibuffer (Vertico + Marginalia).
- **Key Discovery**: which-key shows hints for partial key sequences (built into Emacs).
- **Tabs**: Built-in `tab-line` provides buffer tabs with `nerd-icons` file icons, unsaved-change markers, and automatic buffer grouping. Selecting a group returns to its most recently displayed buffer in the current window.

### Editing
- **Region Expansion**: [expand-region](https://github.com/magnars/expand-region.el) semantically expands selections (`C-=`).
- **Move Text**: [drag-stuff](https://github.com/rejeep/drag-stuff.el) moves lines, words, or regions with `M-<up>`, `M-<down>`, `M-<left>`, and `M-<right>` (disabled in Org buffers to preserve Org's structure commands).
- **Multiple Cursors**: [multiple-cursors](https://github.com/magnars/multiple-cursors.el) edits multiple lines or matched occurrences simultaneously.
- **Repeatable Commands**: `repeat-mode` repeats commands such as `C-x o` with single keys.
- **EditorConfig**: Enforces project indentation and whitespace rules (built into Emacs).
- **Clipboard**: Seamless OS clipboard integration (including macOS terminal frames via `pbcopy`/`pbpaste`).

### Org
- **Capture & Agenda**: Built-in Org with `C-c c` for capturing tasks into `~/org/inbox.org` and `C-c a` for the agenda. All `.org` files under `~/org` are used automatically.
- **Modern Styling**: [org-modern](https://github.com/minad/org-modern) renders bullets, tags, TODO keywords, and folded headings with cleaner glyphs, including in the agenda.
- **Markup Reveal**: [org-appear](https://github.com/awth13/org-appear) shows emphasis markers only while the cursor is on the text, so documents stay visually clean.
- **Linked Notes**: [org-roam](https://www.orgroam.com/) stores linked notes in `~/org-roam/`. Use `C-c n f` to find or create a note, `C-c n i` to insert a link, `C-c n l` to toggle backlinks, `C-c n g` to display a graph, `C-c n c` to capture a note, and `C-c n j` to capture today's daily note. Graph display requires Graphviz. Back up the notes separately; the database is a rebuildable cache.
- **Editing Comforts**: Content folding, native syntax highlighting for source blocks, fast TODO selection, and done-time logging into the `LOGBOOK` drawer.
- **Code Blocks**: Org Babel evaluates Emacs Lisp, Python, shell, JavaScript, and Ruby source blocks with `C-c C-c`. On first use in a local project, Emacs asks whether to trust the project for future evaluations; other files still require confirmation. Trust also applies during export and is saved in Emacs history. External languages require uv, a shell, Bun, and Ruby respectively on `exec-path`. Python blocks without a session run via `uv run -`; session blocks use Org's default Python interpreter.
- **Result Blocks**: Org Babel indents the contents of generated example and source result blocks by two spaces.
- **HTML Export**: `C-c C-e h h` exports a responsive, printable HTML document with automatic light and dark colors, checkbox icons, and copy buttons for source blocks. CSS and JavaScript from `org-html/style.css` and `org-html/script.js` are embedded in the HTML and require no external libraries. Other document content, such as linked images or MathJax, may still require separate resources. Copying requires JavaScript and browser clipboard access; the document remains readable without them.
- **HTML Code Highlighting**: Source blocks are highlighted during export using the available Emacs language modes and [htmlize](https://elpa.nongnu.org/nongnu/htmlize.html), installed automatically by `use-package`. Org requires htmlize 1.34 or later; the package version is not pinned. Unknown or unspecified languages appear as plain text. Highlighting is embedded in the HTML and works without JavaScript.
- **HTML Table of Contents**: On wide screens the table of contents stays on the right and highlights the current section while scrolling, with the preamble and postamble aligned to the text column. Documents without a table of contents use a centered text column. On narrower screens and in print the table of contents appears in the document flow. Highlighting requires JavaScript.
- **Revoke Code Block Trust**: Run `M-x my-org-babel-forget-trusted-project` and select a project to require confirmation again.
- **Ruby Dependencies**: Ruby blocks can declare gems with `require "bundler/inline"` and a `gemfile` block. Bundler must be available for the selected Ruby; missing gems may be installed when the block runs.
- **Japanese Holidays**: [japanese-holidays](https://github.com/emacs-jp/japanese-holidays) marks holidays in `M-x calendar` and includes them in the Org agenda via the diary.

### Git & Version Control
- **Git Interface**: [Magit](https://magit.vc/) for Git operations (`C-x g`).
- **Forge Integration**: [Forge](https://magit.vc/manual/forge/) allows viewing and managing GitHub/GitLab issues and pull requests inside Magit.
- **Diff Highlighting**: [diff-hl](https://github.com/dgutov/diff-hl) displays uncommitted changes in the window margin/fringe and refreshes with Magit.

### Development & Tools
- **Language Servers**: Built-in [Eglot](https://www.gnu.org/software/emacs/manual/html_node/eglot/) for Language Server Protocol integration. `eglot-ensure` starts the server automatically for TypeScript, TSX, JavaScript, and Python buffers; add further hooks for other languages as needed.
- **Tree-sitter**: Emacs 31's built-in `treesit-enabled-modes` automatically switches to Tree-sitter major modes when grammars are available, falling back to the traditional mode otherwise. Install missing grammars with `M-x treesit-install-language-grammar`.
- **Diagnostic Popups**: [flymake-popon](https://codeberg.org/akib/emacs-flymake-popon) shows Flymake diagnostics in a floating popup next to the offending line, similar to inline error display in Zed and VS Code.
- **Project Tree**: [Treemacs](https://github.com/Alexander-Miller/treemacs) can be toggled with `C-x t t`. It follows the current buffer's file and project (`treemacs-follow-mode` and `treemacs-project-follow-mode`), watches for file changes (`treemacs-filewatch-mode`), displays Git status highlights (synchronized with Magit via `treemacs-magit`), renders file and directory icons using Nerd Fonts (`treemacs-nerd-icons`) without directory expansion markers, and displays icons in Dired (`treemacs-icons-dired`).
- **AI Agents**: [agent-shell](https://github.com/xenodium/agent-shell) for interacting with ACP-compatible AI agents (`M-x agent-shell`), using mixed-pitch text and a fixed-pitch prompt spinner. Notifications report completed responses and permission requests outside the selected window.
- **Terminal**: [Ghostel](https://github.com/dakra/ghostel) provides a terminal emulator backed by libghostty-vt (`C-x m` or `M-x ghostel`) with true color, the Kitty keyboard and graphics protocols, hyperlinks, and password-prompt detection. Shell integration (directory tracking and prompt navigation) is injected automatically for bash, zsh, fish, and nushell. The prebuilt native module is downloaded on first use, so no toolchain is required.
- **Terminal Icons**: In graphical frames, installed `Symbols Nerd Font Mono` supplies Nerd Font glyphs emitted by terminal programs in Ghostel. Individual programs may require their own settings to enable icons. Install the symbols-only Nerd Font as described above if the glyphs are missing. In terminal frames, configure a Nerd Font in the outer terminal emulator instead.
- **Project Terminals**: [ghostel-project](https://dakra.github.io/ghostel/#project-integration) (bundled with Ghostel) opens or reuses a terminal in the current project's root (`C-x p m`) and lists the project's terminals (`C-x p M`). Both are available from the `C-x p p` dispatch menu, and `C-x p k` kills project terminals too. Terminals are matched by their current directory and the project they were created in.
- **Shell Integration Extensions**: Bundled Ghostel extensions handle programs that need a real terminal. `ghostel-shell-command` runs asynchronous commands (`M-&`, Dired's `&`, `project-async-shell-command`) in a ghostel buffer; `ghostel-eshell` runs Eshell visual commands such as vim, htop, and less in dedicated Ghostel buffers; `ghostel-comint` renders comint output (`M-x shell`, REPLs) with Ghostty's VT parser, including OSC 8 hyperlinks. Fullscreen TUIs still need `M-x ghostel`.
- **Markdown**: [markdown-mode](https://jblevins.org/projects/markdown-mode/) with native syntax-highlighted code blocks and markup hiding. Generated HTML previews mirror the source path under `~/.emacs.d/markdown-preview/` instead of being written beside the Markdown file.

### System & Environment
- **Startup Dashboard**: [dashboard](https://github.com/emacs-dashboard/dashboard) shows recent files, projects, bookmarks, and today's Org agenda at startup. Use `M-x dashboard-open` to revisit it, `g` to refresh, and `RET` to open an item.
- **Notifications**: [alert](https://github.com/jwiegley/alert) uses macOS notifications on macOS and the minibuffer on other systems.
- **Environment Variables**: [exec-path-from-shell](https://github.com/purcell/exec-path-from-shell) syncs shell `$PATH` and variables in graphical frames and daemon sessions.
- **History & Revert**: Persistent minibuffer history (`savehist-mode`), recent files (`recentf-mode`), cursor position restoration (`save-place-mode`), and automatic buffer reload on external file changes (`global-auto-revert-mode`).
- **Backups and Locks**: Backups and editing locks are kept in `backups/` and `locks/` under the configuration directory. Lock collision detection requires other Emacs instances editing the same files to use the same lock directory; it does not coordinate across different local directories or hosts.
- **Mouse Support**: Terminal mouse click, drag, and scrolling enabled (`xterm-mouse-mode`).
- **Kitty Keyboard Protocol**: [kkp](https://github.com/benotn/kkp) enables `global-kkp-mode` in terminal frames for richer key events (e.g. `C-S-` combinations, Hyper/Super) when the terminal supports it; `M-x kkp-status` reports support.

## Keybindings Quick Reference

| Category | Keybinding | Command / Function |
| :--- | :--- | :--- |
| **Minibuffer** | `C-x b` | `consult-buffer` (switch buffer & recent files) |
| | `M-s l` | `consult-line` (search lines in buffer) |
| | `M-s r` | `consult-ripgrep` (search project with ripgrep) |
| | `M-s d` | `consult-find` (find file in project) |
| | `M-g g` | `consult-goto-line` (jump to line with preview) |
| | `M-g i` | `consult-imenu` (jump to symbol / heading) |
| | `M-y` | `consult-yank-pop` (browse kill ring history) |
| | `C-.` / `C-;` | `embark-act` / `embark-dwim` |
| | `C-h B` | `embark-bindings` |
| **Editing** | `C-=` | `er/expand-region` (expand selection semantically) |
| | `M-<up>` / `M-<down>` / `M-<left>` / `M-<right>` | `drag-stuff` (move line, word, or region; except in Org) |
| | `C-S-c C-S-c` | `mc/edit-lines` (edit all lines in selection) |
| | `C->` / `C-<` | `mc/mark-next-like-this` / `previous` |
| | `C-c C-<` | `mc/mark-all-like-this` |
| **Org** | `C-c a` | `org-agenda` (agenda for `~/org`) |
| | `C-c c t` | `org-capture` (task) |
| | `C-c c C` | Finish capture |
| | `C-c l` | `org-store-link` (link to current location) |
| | `C-c C-e` | Export dispatcher (in Org buffer) |
| | `TAB` / `S-TAB` | Fold / unfold (in Org buffer) |
| **Git** | `C-x g` | `magit-status` |
| | `N` (in Magit) | `forge-pull` (fetch forge issues & PRs) |
| | `s` / `u` / `c c` | Stage / Unstage / Commit in Magit |
| **Web & Docs** | `C-c C-x C-m` | `markdown-toggle-markup-hiding` |
| **Tabs** | `C-x <left>` / `C-x <right>` | `tab-line-switch-to-prev-tab` / `tab-line-switch-to-next-tab` |
| **Tools** | `M-x eglot` | Start Language Server Protocol client |
| | `C-x t t` | Toggle the Treemacs project tree |
| | `C-x m` | Open a Ghostel terminal |
| | `C-x p m` / `C-x p M` | Open or list Ghostel terminals in the current project |
| | `C-x p a` | Open an AI agent shell in the current project |
| | `M-&` | Run an asynchronous shell command in a Ghostel terminal |
| | `C-c s a` / `C-c s b` | Start an AI agent shell / switch between shells |
| | `C-c s f` / `C-c s d` | Add a file or selection / context at point to an agent prompt |

## Additional Setup

### AI Agents (`agent-shell`)
Install and authenticate an agent separately (see [agent-shell installation](https://github.com/xenodium/agent-shell#agent-installation)). Codex is the default agent; ensure `codex-acp` is on `exec-path`. Press `C-c s a` to start or reuse a shell, and `C-c s b` to switch between existing shells. To start another agent, use its dedicated command, such as `M-x agent-shell-anthropic-start-claude-code` or `M-x agent-shell-google-start-gemini`. In a file buffer, `C-c s f` adds the current file or active region to the prompt; `C-c s d` adds context at point. These commands target the relevant shell for the current project. In the shell, use `RET` for newline, `C-c C-c` to submit, and `C-c C-k` to interrupt. Transcripts, screenshots, and worktrees are kept under `.agent-shell/` in `user-emacs-directory` instead of each project directory.

When resuming a session, agent-shell displays the full conversation history if the agent supports ACP `session/load`. Otherwise it falls back to resuming without replaying the history. Loading a long history can take time.

To open agent-shell for another project, press `C-x p p`, select the project, and choose `a` (Agent shell) from the project action menu.

### Org Files
Org data lives outside this repository in `~/org/`. The directory is scanned automatically for agenda files, and the first task capture creates a `Tasks` section in `~/org/inbox.org`. Back up `~/org` separately if needed.

### Org Babel Examples
Paste a block into an Org file and press `C-c C-c` inside it. The output is inserted below the block. These examples declare their dependencies inline; the first run may download them.

JavaScript uses Bun and axios to construct a URL with encoded query parameters without making a network request:

```org
#+begin_src js :results output
  import axios from "axios@1.7.9";

  const url = axios.getUri({
    url: "https://example.com/search",
    params: { q: "org babel", page: 1 },
  });
  console.log(url);
#+end_src
```

Python uses uv and httpx to construct a URL with encoded query parameters without making a network request:

```org
#+begin_src python :results output
  # /// script
  # dependencies = ["httpx==0.28.1"]
  # ///
  import httpx

  request = httpx.Request("GET", "https://example.com/search", params={"q": "org babel", "page": 1})
  print(request.url)
#+end_src
```

Ruby uses Bundler Inline and HTTParty to construct a URL with encoded query parameters without making a network request:

```org
#+begin_src ruby :results output
  require "bundler/inline"

  gemfile do
    source "https://rubygems.org"
    gem "httparty", "0.23.2"
  end

  request = HTTParty::Request.new(Net::HTTP::Get, "https://example.com/search", query: { q: "org babel", page: 1 })
  puts request.uri
#+end_src
```

Bundler Inline requires Bundler and a Ruby version compatible with the declared gems; for example, `httparty` 0.23.2 requires Ruby 2.7 or later. Inline version constraints do not lock every transitive dependency.

### Japanese Holidays
Japanese national holidays are calculated locally by `japanese-holidays` and replace the default `calendar-holidays`, so unrelated holidays such as Thanksgiving are not shown. They are highlighted in `M-x calendar` and appear as `Diary:` entries in the Org agenda (`org-agenda-include-diary`), including month view.

### Language Servers (`Eglot`)
Install the language server for your language and ensure its executable is available on `exec-path`. Open a source file in its project and run `M-x eglot RET`. Use `M-.` to find definitions, `M-,` to return, `M-x completion-at-point` for completion, `M-x eglot-rename` to rename symbols, and `M-x eglot-code-actions` for code actions. To automate, add `eglot-ensure` to the major mode's hook. `eglot-autoshutdown` stops the server when its last buffer is closed, and `read-process-output-max` is raised to 1 MiB for LSP traffic.

## Files

- `early-init.el`: Early startup settings, including the macOS native-compilation workaround and restoration of the saved graphical frame size.
- `init.el`: Package, display, and backup settings.
- `lisp/homebrew.el`: Homebrew executable and prefix detection.
- `lisp/my-os-appearance.el`: Local package for detecting OS appearance changes and calling registered functions.
- `custom.el`: Settings managed by Emacs Customize (auto-loaded).
- `LICENSE`: MIT License.
- `elpa/`, `eln-cache/`, `backups/`, `markdown-preview/`, `frame-size.el`: Installed packages, compiled cache, backups, generated Markdown previews, and the saved graphical frame size (excluded from Git).
