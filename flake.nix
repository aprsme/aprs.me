{
  description = "aprs.me - Phoenix LiveView APRS packet mapping platform";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };

    systems.url = "github:nix-systems/default";

    pre-commit-hooks = {
      url = "github:cachix/pre-commit-hooks.nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      flake-parts,
      systems,
      pre-commit-hooks,
    }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      # nixpkgs 26.11 dropped x86_64-darwin support
      systems = builtins.filter (s: s != "x86_64-darwin") (import systems);

      perSystem =
        {
          config,
          self',
          inputs',
          pkgs,
          system,
          ...
        }:
        {
          _module.args.pkgs = import nixpkgs {
            inherit system;
            overlays = [
              # Pin specific Elixir and Erlang versions to match .tool-versions
              # Elixir 1.20.2-otp-29, Erlang 29.0.4
              (
                final: prev:
                let
                  # The pinned nixpkgs ships OTP 29.0.3, whose bundled ERTS the
                  # container scan flags for CVE-2026-59251, CVE-2026-55737 and
                  # CVE-2026-55953 — all fixed in 29.0.4. Only the source tarball
                  # moves: same nixpkgs, same build recipe, one patch version.
                  erlang29 = prev.beam.interpreters.erlang_29.overrideAttrs (_old: rec {
                    version = "29.0.4";

                    src = prev.fetchzip {
                      url = "https://github.com/erlang/otp/archive/refs/tags/OTP-${version}.tar.gz";
                      hash = "sha256-Wq1aQ5a8IBJfY/N3f4AnfoSvodgdFo9lYEWpBy5YYTU=";
                    };
                  });

                  # Elixir and every mixRelease build must be built against the
                  # same interpreter, or the release bundles 29.0.3's ERTS again.
                  beam29 = prev.beam.packagesWith erlang29;
                in
                {
                  erlang = erlang29;

                  elixir = beam29.elixir_1_20;

                  beamPackages = beam29.extend (
                    self: super: {
                      elixir = super.elixir_1_20;
                    }
                  );
                }
              )
            ];
          };

          # Development shell with PostgreSQL (PostGIS), LSPs, formatters
          devShells.default = pkgs.callPackage ./nix/shell.nix {
            pre-commit-hooks = inputs.pre-commit-hooks.lib.${system};
          };

          # Nix formatter for flake files
          formatter = pkgs.nixfmt;
        };
    };
}
