{
  description = "nano-ui browser application (WebAssembly + WebGL2 backend)";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs = { nixpkgs, ... }:
    let
      systems = [ "x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (s: f nixpkgs.legacyPackages.${s});
    in
    {
      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          # Native build tools needed by build-wasi-deps.sh, post-link.mjs,
          # and optional local static serving. Install the GHC wasm toolchain
          # separately via ghc-wasm-meta (see README.md).
          nativeBuildInputs = with pkgs; [
            cmake
            git
            ninja
            nodejs
            perl
            pkg-config
            python3
          ];
        };
      });
    };
}
