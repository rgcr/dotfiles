# My Personal Configuration

I use [**GNU Stow**](https://www.gnu.org/software/stow/) to handle my dotfiles.

### 📦 Installation

- macOS: `brew install stow`
- Arch Linux: `pacman -S stow`

---

## Requirements

### `vim-plug` for Vim

```bash
mkdir -p ~/.vim/autoload
curl -fLo ~/.vim/autoload/plug.vim --create-dirs \
  https://raw.githubusercontent.com/junegunn/vim-plug/master/plug.vim
```

### Neovim

Neovim requires Git; its plugin manager installs automatically on first launch.

### [`antidote`](https://github.com/mattmc3/antidote) for ZSH

- macOS: `brew install antidote`
- Arch Linux: `pacman -S zsh-antidote`

### SwayNotificationCenter for Sway

- Arch Linux: `pacman -S swaync`


---

## Installation

### 🔗 Link the config you want

```bash
stow --no-folding -d . -t ~ -vR <config>
```

Example:

```bash
stow --no-folding -d . -t ~ -vR zsh
```

Or deploy all normal home dotfiles with:

```bash
./deploy.sh install
```

### To remove a specific config

```bash
stow --no-folding -d . -t ~ -vD <config>
```

### To remove all configs

```bash
stow --no-folding -d . -t ~ -vD *
```

Run `./deploy.sh` with no parameters to show usage.

---

## Notes

### Hammerspoon 2

```bash
brew install --cask hammerspoon/tap/hammerspoon2
./deploy.sh install --packages hammerspoon2
```

The JavaScript config lives in `hammerspoon2/.config/Hammerspoon2/` and links to
`~/.config/Hammerspoon2/`. Grant Hammerspoon 2 Accessibility access in macOS.
Run only one Hammerspoon version at a time; both bind the same shortcuts.

- `Ctrl+.` then an app key: focus an app; then `.`: previous window.
- `Ctrl+.` then `Space`, or `Cmd+Ctrl+Option+Space`: search windows.
- `Ctrl+.` then `r`: run `~/.local/bin/spacesctl arrange` asynchronously.
- `Cmd+Shift+1–9`: move the focused window to that desktop without following it.
- `Cmd+Ctrl+Option+r`: reload the config.

To free `Cmd+Shift+3/4/5`, remap screenshots in **System Settings → Keyboard →
Keyboard Shortcuts → Screenshots** to `Cmd+Ctrl+Option+3/4/5` (screen / selection /
toolbar). These macOS settings are separate from Stow deployment. Destination
desktops must already exist; fullscreen and all-desktop windows cannot be moved.

Edit `~/.config/spacesctl/config.toml` to change desktop assignments. The shortcut
and CLI share that layout. The native alternative is commented out in `arrange.js`
for reference and is not loaded.

The Lua `hammerspoon` package remains available for rollback: quit Hammerspoon 2
and open Hammerspoon. Enable only the chosen version in Login Items.

### Herdr sessions

`hctl` provides command-line tools for Herdr App and TUI: save workspace layouts,
restore agent sessions, and resize App panes.

- `hctl session save` saves the App layout and exact agent references; keeps three snapshots.
- `hctl session restore` previews the App restore; add `--apply` to execute it.
- `hctl session list` lists snapshots; `--snapshot ID` selects one when restoring.

The App's **Restore** button previews changes before applying them. Running programs
stay untouched; missing agent references reopen as shells and are reported.
Auto-restore only handles existing recovery panes; manually restore to reopen closed spaces.
Snapshots and restore progress live in `~/.local/state/herdr-app-sessions`.

Core 0.1.23 also resumes kept programs that support OSC 7577, including compatible Pi
versions. The mod leaves those running programs alone. Other agents still need an
exact session reference; it never guesses with `--last` or `--continue`.

Herdr TUI 0.9.5 restores its own layout and Codex, Pi, and Claude conversations
after a server restart, once a client attaches. Install/update the official hooks
with `herdr integration install codex`, `herdr integration install pi`, and
`herdr integration install claude`. The Zsh `codex` wrapper uses `--no-daemon`
inside TUI so the integration can register new conversation IDs. Missing or
unconfirmed references are reported; restore never guesses a conversation.
Existing shells need `source ~/.functions.sh`; absolute executable paths bypass
the wrapper. Herdr App keeps its usual Codex behavior.

TUI's native restore handles all three agents without the App helper;
`hctl session import --session NAME --apply` imports an App snapshot into an empty TUI,
so it must not run after native recovery in a populated TUI.

For manual **TUI** snapshots, use `hctl session save --tui`,
`hctl session preview --tui`, and `hctl session restore --tui --apply`.
Outside TUI, add `--session NAME`. Without `--tui`, commands use App snapshots.
Save, preview, restore, and list automatically use readable output and wait for
Enter when both input and output are terminals. Restore asks for confirmation.
Captured output stays JSON; restore only previews unless `--apply` is supplied.
`--apply` runs without prompts, even in a terminal. `--interactive` (or `-i`)
remains available to force interactive mode.
The shortcuts are `Ctrl+A` then `Shift+S` (save), `Shift+V` (preview), and
`Ctrl+R` (restore with confirmation). `hctl session list --tui` lists the latest three;
`--snapshot ID` selects one for preview or restore.

TUI snapshots live in `hctl-snapshots` beside that server's socket
(`~/.config/herdr/hctl-snapshots` for the default server). Restore reopens missing
tabs and exact agent sessions, preserving running programs and existing layouts.
If a pane was removed from a still-open tab, it reports the changed layout instead
of rebuilding it. Unsupported programs are saved as shells with a warning.

### `i3-hibernate` config requires `sudo` privileges

```bash
./deploy.sh install --i3-hibernate
```

### `sway-hibernate` system sleep config requires `sudo` privileges

```bash
./deploy.sh install --sway-hibernate
```

This uses `suspend-then-hibernate`: the laptop suspends first, then writes RAM to
disk after 30 minutes so the session can survive a drained battery. This requires
working Linux hibernation support, including a swap partition or swap file
configured as the kernel resume device.

# Portable deployment

Run `make help`, `make check`, `make deploy`, or `make doctor` from this checkout.
Use `make -C /path/to/checkout ...` from elsewhere. The checkout can be standalone
or inside a dotfiles collection. `TARGET=/existing/home` changes the target home;
`PLATFORM=darwin|linux` selects package defaults. No directory migration is required.
The Makefile calls the self-contained `deploy.sh`; package lists live in that script.
You can also run `./deploy.sh check`, `install`, `status`, or `uninstall`, with
`--home /existing/home` and optional `--platform darwin|linux` / `--packages zsh tmux`.
Requires Bash and GNU Stow; Make is optional.
Conflicts are reported without adopting or overwriting files. Checks run before
deployment, but applying changes is not an atomic transaction.
See [agent instructions](AGENTS.md). In a grouped setup, the parent directory has
its own Makefile and agent instructions.

