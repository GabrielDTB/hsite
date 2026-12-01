{
  nixConfig = {
    allow-import-from-derivation = "true";
    bash-prompt = "[hakyll-nix]λ ";
    extra-substituters = [
      "https://cache.iog.io"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
    ];
  };

  inputs.haskellNix.url = "github:input-output-hk/haskell.nix";
  inputs.nixpkgs.follows = "haskellNix/nixpkgs-unstable";
  inputs.flake-utils.url = "github:numtide/flake-utils";

  outputs =
    {
      self,
      nixpkgs,
      flake-utils,
      haskellNix,
    }:
    flake-utils.lib.eachDefaultSystem (
      system:
      let
        overlays = [
          haskellNix.overlay
          (final: prev: {
            live-server = prev.live-server.overrideAttrs (old: rec {
              version = "0.11.1-unstable-2026-08-21";
              src = final.fetchFromGitHub {
                owner = "lomirus";
                repo = "live-server";
                rev = "5175c4e54979be332aa25f5eeca7d32d078aeb04";
                hash = "sha256-Ro+OhBj3GTP1sWOQ1uuDUeZoZr1DxMMX/SeGB+co4Mc=";
              };
              cargoDeps = final.rustPlatform.fetchCargoVendor {
                inherit src;
                hash = "sha256-sDgQ4J/bYKeNsnqMCS05RRB+YUshL1Rtf8mVxPgt544=";
              };
              doCheck = false;
            });
            hakyllProject = final.haskell-nix.project' {
              src = ./ssg;
              compiler-nix-name = "ghc9122";
              modules = [ { doHaddock = false; } ];
              shell.buildInputs = [
                hakyll-site
                final.lightningcss
                final.live-server
              ];
              shell.tools = {
                cabal = { };
                hlint = { };
                haskell-language-server = { };
                fourmolu = { };
              };
            };
          })
        ];

        pkgs = import nixpkgs {
          inherit overlays system;
          inherit (haskellNix) config;
        };

        flake = pkgs.hakyllProject.flake { };

        executable = "ssg:exe:hakyll-site";

        hakyll-site = pkgs.writeShellApplication {
          name = "hakyll-site";
          runtimeInputs = [
            pkgs.lightningcss
            pkgs.live-server
          ];
          text = ''
            exec ${flake.packages.${executable}}/bin/hakyll-site "$@"
          '';
        };

        website = pkgs.stdenv.mkDerivation {
          name = "website";
          src = pkgs.nix-gitignore.gitignoreSourcePure [
            ./.gitignore
            ".git"
            ".github"
          ] ./.;

          # LANG and LOCALE_ARCHIVE are fixes pulled from the community:
          #   https://github.com/jaspervdj/hakyll/issues/614#issuecomment-411520691
          #   https://github.com/NixOS/nix/issues/318#issuecomment-52986702
          #   https://github.com/MaxDaten/brutal-recipes/blob/source/default.nix#L24
          LANG = "en_US.UTF-8";
          LOCALE_ARCHIVE = pkgs.lib.optionalString (
            pkgs.buildPlatform.libc == "glibc"
          ) "${pkgs.glibcLocales}/lib/locale/locale-archive";

          buildPhase = ''
            ${hakyll-site}/bin/hakyll-site build --verbose
          '';

          installPhase = ''
            mkdir -p "$out/dist"
            cp -a dist/. "$out/dist"
          '';
        };

      in
      flake
      // rec {
        apps = {
          default = flake-utils.lib.mkApp {
            drv = hakyll-site;
            exePath = "/bin/hakyll-site";
          };
        };

        packages = {
          inherit hakyll-site website;
          default = website;
        };
      }
    );
}
