# dotfiles

macOS (`aarch64-darwin`) config using [Lix](https://lix.systems/), [nix-darwin](https://github.com/nix-darwin/nix-darwin), [Home Manager](https://github.com/nix-community/home-manager), and [nix-homebrew](https://github.com/zhaofengli/nix-homebrew).

Private identity (`hostname`, `username`, `git`, `sshConfig`) is pulled from `nix-secrets` via `modules/flake/meta.nix`.

## Install

Requires Xcode CLT (`xcode-select --install`) and GitHub SSH access.

```sh
# Install Lix (then open a new shell)
curl -sSf -L https://install.lix.systems/lix | sh -s -- install

# Clone
git clone git@github.com:nathanhlouie/dotfiles.git ~/Documents/dotfiles
cd ~/Documents/dotfiles

# Bootstrap nix-darwin
nix run github:nix-darwin/nix-darwin#darwin-rebuild -- switch --sudo --flake .#<hostname>

# Or if nix-darwin is already installed
darwin-rebuild switch --sudo --flake .#<hostname>
```

## Usage

```sh
nh darwin switch [-u]
```

## Structure

```text
.
├── flake.lock
├── flake.nix
├── modules
│   ├── apps
│   │   ├── firefox.nix
│   │   └── rex.nix
│   ├── flake
│   │   ├── host.nix
│   │   ├── meta.nix
│   │   └── parts.nix
│   ├── system
│   │   ├── homebrew.nix
│   │   ├── macos.nix
│   │   └── nix.nix
│   └── workspace
│       ├── ai.nix
│       ├── dev.nix
│       ├── shell.nix
│       └── terminal.nix
└── README.md
```

