{ inputs }:
final: prev:
let
  inherit (final) callPackage lib;
in
{
  # numtide/llm-agents.nix dropped its `overlays.default` output in the
  # 2026-07 restructure; recreate it here so `pkgs.llm-agents.<pkg>` keeps
  # working. Expose the flake's packages as-is, built against its own tested
  # nixpkgs pin rather than our stable package set. Do not use the upstream
  # shared-nixpkgs overlay here: it would build against our stable nixpkgs.
  llm-agents = inputs.llm-agents.packages.${final.stdenv.hostPlatform.system};

  agy-acp-server = callPackage ../packages/development/misc/agy-acp-server.nix { };

  bud = callPackage ../packages/development/misc/bud { };

  collab-edit = callPackage ../packages/development/misc/collab-edit { };

  design-doc-tools = callPackage ../packages/development/misc/design-doc-tools { };

  github-gitignore = callPackage ../packages/data/misc/github-gitignore.nix { };

  gitignores = callPackage ../packages/development/misc/gitignores.nix { };

  # Unreleased upstream master for OSC 8 hyperlink support (PR #1360), so
  # clickable links survive mosh sessions. Both ends need it: the server's
  # terminal emulator must keep the hyperlink state and the client must draw it.
  # Drop once nixpkgs ships a release containing mobile-shell/mosh#1360.
  mosh =
    assert lib.assertMsg (prev.mosh.version == "1.4.0")
      "nixpkgs mosh is now ${prev.mosh.version}; check whether it includes OSC 8 support (mobile-shell/mosh#1360) and drop this override.";
    prev.mosh.overrideAttrs (old: {
      version = "1.4.0-unstable-2026-03-22";
      src = final.fetchFromGitHub {
        owner = "mobile-shell";
        repo = "mosh";
        rev = "decd9b705eb81626f694335b8d5940538beb06da";
        hash = "sha256-SsIj2JCDw7qkJ0NiX0FEQVYM0ATFpC9O/m7jycri0nU=";
      };
      # Keep nixpkgs' local patches; drop the fetched protobuf 23 fix, which
      # master already contains.
      patches = builtins.filter (p: !lib.isDerivation p) old.patches;
    });

  home-assistant = prev.home-assistant.override (old: {
    packageOverrides = lib.composeExtensions (old.packageOverrides or (_: _: { })) (
      pyFinal: pyPrev:
      let
        inherit (pyFinal) callPackage;
      in
      {
        magicattr = callPackage ../packages/development/python-modules/magicattr { };

        # gehome 2026.12.0 requires this release; nixpkgs has 2026.8.0. Drop
        # once nixpkgs catches up.
        gehomesdk = pyPrev.gehomesdk.overridePythonAttrs (
          old:
          lib.optionalAttrs (lib.versionOlder old.version "2026.12.0") rec {
            version = "2026.12.0";
            src = final.fetchPypi {
              pname = "gehomesdk";
              inherit version;
              hash = "sha256-IfY0zELgV/+2LFHAeo4TaCppAk0Yk0Juc/yQjQajjyc=";
            };
          }
        );
      }
    );
  });

  home-assistant-custom-components =
    prev.home-assistant-custom-components
    // (
      let
        inherit (final.home-assistant.python3Packages) callPackage;
      in
      {
        bhyve = callPackage ../packages/servers/home-assistant/custom-components/bhyve.nix { };

        # Two fixes for Home Assistant 2026.11, neither released upstream:
        # - the device registry rejects the deprecated `via_device` parameter
        #   on the image platform (schmittx/home-assistant-eero#180, patch
        #   from the open pull request #186);
        # - the logo for the guest network QR code is read from a
        #   container-only `/config` path.
        # Drop each once a release contains it.
        eero = prev.home-assistant-custom-components.eero.overrideAttrs (old: {
          patches = (old.patches or [ ]) ++ [
            ../packages/servers/home-assistant/custom-components/eero-via-device-id.patch
          ];
          postPatch = (old.postPatch or "") + ''
            substituteInPlace custom_components/eero/api/const.py \
              --replace-fail '"/config/custom_components/eero/api/images/logo_icon_white_background.png"' \
                'str(__import__("pathlib").Path(__file__).parent / "images" / "logo_icon_white_background.png")'
          '';
        });
        gehome = callPackage ../packages/servers/home-assistant/custom-components/gehome.nix { };
      }
    );

  nerdifyFont = callPackage ./nerdify-font.nix { };
}
