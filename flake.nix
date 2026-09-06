{
  description = "aprs.me - Phoenix LiveView APRS packet mapping platform";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };

    systems.url = "github:nix-systems/default";
  };

  outputs =
    inputs@{
      self,
      nixpkgs,
      flake-parts,
      systems,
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
              # Dockerfile build args: Elixir 1.20.4, Erlang 29.0.6.
              (
                final: prev:
                let
                  # nixpkgs' OTP 29 set is 29.0.6, the 2026-09-01 security
                  # release: its ERTS carries the fixes for the eleven high
                  # CVEs 29.0.5 is flagged for, CVE-2026-75538 (signed length
                  # overflow in the inet TCP driver, reachable from an
                  # unauthenticated peer) among them. Elixir 1.20.4 likewise
                  # clears CVE-2026-75758.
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
          devShells.default = pkgs.callPackage ./nix/shell.nix { };

          # Nix formatter for flake files
          formatter = pkgs.nixfmt;
        };
    };
}
