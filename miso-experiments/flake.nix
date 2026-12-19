{
  description = "Miso toolchain (shared by miso-experiments and brainfuck-emulator)";

  # Miso's cachix cache. Only used if it's also configured in nix.settings
  # (or accept-flake-config is enabled).
  nixConfig = {
    extra-substituters = [ "https://haskell-miso-cachix.cachix.org" ];
    extra-trusted-public-keys = [
      "haskell-miso-cachix.cachix.org-1:m8hN1cvFMJtYib4tj+06xkKt5ABMSGfe8W7s40x1kQ0="
    ];
  };

  # Deliberately NOT following another nixpkgs: miso's WASM/GHCJS toolchains
  # need miso's own pins, which are also what its binary cache has builds for.
  inputs.miso.url = "github:dmjio/miso";

  outputs =
    { miso, ... }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];
      forAllSystems = f: miso.inputs.nixpkgs.lib.genAttrs systems f;
    in
    {
      devShells = forAllSystems (
        system:
        let
          pkgs = miso.inputs.nixpkgs.legacyPackages.${system};
          shells = miso.devShells.${system};
        in
        {
          # miso's HLS shell + zlib (common Haskell deps link against it)
          default = shells.hls.overrideAttrs (old: {
            buildInputs = (old.buildInputs or [ ]) ++ [ pkgs.zlib ];
          });
          native = shells.native;
          wasm = shells.wasm;
          ghcjs = shells.ghcjs;
          typescript = shells.typescript;
        }
      );
    };
}
