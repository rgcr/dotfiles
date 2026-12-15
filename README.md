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

