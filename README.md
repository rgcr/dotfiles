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

### To remove the default packages for this platform

```bash
./deploy.sh uninstall
```

Run `./deploy.sh` with no parameters to show usage.

---

## Notes

### Herdr sessions

Use `hctl` to save layouts, restore agent sessions, and resize App panes.
Commands use Herdr App by default; add `--tui` for TUI sessions.

App recovery runs automatically when `hctl` is available. Saving stays manual.
Run `hctl --help` for commands and examples.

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

## Portable deployment

This checkout works on its own or inside a dotfiles collection. Bash and GNU
Stow are required. Make is optional.

Run `make help`, `make check`, `make deploy`, or `make doctor` from this checkout.
From elsewhere, use `make -C /path/to/checkout check`. Set `TARGET=/existing/home`
to change the target home or `PLATFORM=darwin` or `PLATFORM=linux` to select
platform defaults.

The Makefile calls `deploy.sh`, which defines the package lists. Run it directly
with `check`, `install`, `status`, or `uninstall`. For example, to preview two
packages in another home directory, run
`./deploy.sh check --home /existing/home --packages zsh tmux`.

Deployment checks for conflicts before making changes and leaves conflicting
files in place. If installation fails partway through, some links may already
have changed. See the [agent instructions](AGENTS.md) for details.
