{
  description = "Playground toolchains";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

    # spago, purs-tidy, purescript-language-server, ...
    purescript-overlay = {
      url = "github:thomashoneyman/purescript-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    { nixpkgs, purescript-overlay, ... }:
    let
      systems = [
        "x86_64-linux"
        "aarch64-darwin"
      ];
      forAllSystems =
        f:
        nixpkgs.lib.genAttrs systems (
          system:
          f (
            import nixpkgs {
              inherit system;
              overlays = [ purescript-overlay.overlays.default ];
            }
          )
        );
    in
    {
      devShells = forAllSystems (
        pkgs:
        let
          hs = pkgs.haskellPackages;

          haskell = with hs; [
            ghc
            cabal-install
            haskell-language-server
            hlint
            cabal-fmt
          ];

          scala = with pkgs; [
            openjdk
            sbt
            coursier
          ];

          agda = [ (pkgs.agda.withPackages (ps: [ ps.standard-library ])) ];

          purescript = with pkgs; [
            purs
            spago-unstable
            purs-tidy-bin.purs-tidy-0_10_0
            purs-backend-es
            purescript-language-server
            nodejs
            esbuild
          ];

          rust = with pkgs; [
            rustc
            cargo
            clippy
            rustfmt
            rust-analyzer
            cargo-edit
            cargo-watch
            pkg-config
            openssl
          ];

          opengl = with pkgs; [
            freeglut
            libGL
            libGLU
          ];

          esp32 = with pkgs; [
            esptool
            mpremote
            (micropython.overrideAttrs { doCheck = false; })
            python3
            pyright
          ];
        in
        {
          default = pkgs.mkShell {
            packages =
              haskell
              ++ scala
              ++ agda
              ++ purescript
              ++ rust
              ++ opengl
              ++ esp32
              ++ [
                pkgs.zlib
                pkgs.sqlite
              ];
            JAVA_HOME = "${pkgs.openjdk}";
            # Required by rust-analyzer
            RUST_SRC_PATH = "${pkgs.rustPlatform.rustLibSrc}";
          };
        }
      );
    };
}
