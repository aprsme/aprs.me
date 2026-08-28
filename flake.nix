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
              # Pin the BEAM toolchain to OTP 29 / Elixir 1.20, matching the
              # Dockerfile build args: Elixir 1.20.3, Erlang 29.0.5.
              (
                final: prev:
                let
                  # nixpkgs' OTP 29 set is 29.0.5, which carries the ERTS fixes
                  # for CVE-2026-59251, CVE-2026-55737 and CVE-2026-55953 that
                  # the container scan flagged in 29.0.3.
                  #
                  # Elixir and every beamPackages build must come from this same
                  # set, or they link against the default OTP 28 ERTS.
                  beam29 = prev.beam29Packages;
                in
                {
                  erlang = beam29.erlang;
                  elixir = beam29.elixir_1_20;
                  beamPackages = beam29.overrideScope (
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
