{
  description = "A Flake for my dotfiles";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs?ref=nixos-unstable";
    flake-utils.url = "github:numtide/flake-utils";
  };

  outputs =
    {
      nixpkgs,
      flake-utils,
      ...
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        pkgs = import nixpkgs { inherit system; };
        inherit (pkgs) lib stdenv;

        /*
          kwm and its input manager kwim are not in nixpkgs yet, so their
          packages come from the head of the pull request that adds them.

          TODO: use pkgs.kwm once NixOS/nixpkgs#550395 is merged.
        */
        fromPullRequest =
          name: sha256:
          pkgs.callPackage (
            builtins.fetchurl {
              url = "https://raw.githubusercontent.com/NixOS/nixpkgs/a1b0991d4dadb8474b1ba9caeb7ce90fc2491004/pkgs/by-name/kw/${name}/package.nix";
              inherit sha256;
            }
          );
        kwim = fromPullRequest "kwim" "170yryzz8wnp6g5nmqrq8wb89z32pmzwqmz4a8iny1amv6h3x0rc" { };
        kwm = fromPullRequest "kwm" "1byd1k3hf5zzz47hzj7l61xdifygs4iabamb4d3m80g389m0gf2v" {
          inherit kwim;
        };
      in
      {
        devShells.default = pkgs.mkShell {
          packages = with pkgs; [
            gnumake
            stow
            git
            bash-language-server
            shfmt
            lua-language-server
            vim-language-server
            ff2mpv-rust

            # make check
            shellcheck
            nixfmt
            biome
          ];
        };

        # Programs whose configs make check loads, for the CI
        devShells.check = pkgs.mkShell {
          packages =
            with pkgs;
            [
              gnumake
              git
              bashInteractive
              shellcheck
              vim
              neovim
              tmux
              emacs-nox
              helix
              nixfmt
              biome
            ]
            ++ lib.optionals stdenv.hostPlatform.isLinux [
              river
              kwm
            ];
        };
      }
    );
}
