# my-app (nano-ui + WebAssembly)

Starter template for a browser `nano-ui` application compiled with GHC's WebAssembly backend using `nano-ui-sdl-web` (HarfBuzz/FreeType text shaping via SDL3_ttf and WebGL2 rendering).

## Prerequisites (Linux and macOS)

- [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta) (GHC 9.14 wasm32 toolchain, `wasm-opt`, and Node.js)
- `cmake`, `ninja`, `pkg-config`, `perl`, `git`, and `python3` (all included in `nix develop`)

## 1. One-time WASI C libraries

Cross-compile FreeType, HarfBuzz, SDL3, and SDL3_ttf for `wasm32-wasi` into `~/.nano-ui-wasi` once per machine:

```bash
source ~/.ghc-wasm/env
cabal unpack nano-ui-sdl-web
nano-ui-sdl-web-0.2.0.0/scripts/build-wasi-deps.sh
```

## 2. Build and serve

### Standard GHC wasm pipeline (for Vite, esbuild, or custom HTML)

```bash
source ~/.ghc-wasm/env
export PKG_CONFIG_PATH=~/.nano-ui-wasi/lib/pkgconfig

wasm32-wasi-cabal build -j1 my-app
wasm="$(wasm32-wasi-cabal list-bin my-app)"
mkdir -p dist-web
"$(wasm32-wasi-ghc --print-libdir)/post-link.mjs" -i "$wasm" -o dist-web/ghc_wasm_jsffi.js
wasm-opt --strip-debug -O2 "$wasm" -o dist-web/main.wasm
```

Serve `dist-web/main.wasm` and `dist-web/ghc_wasm_jsffi.js` with `web/nano-ui-sdl-web.js`, `web/main.js`, `web/fonts/inter-extended.ttf` (from `nano-ui-sdl-web`'s Cabal `data-files` or unpacked tarball), and `@bjorn3/browser_wasi_shim`.

### Zero-config static bundle

To assemble a self-contained `dist-web/` directory without a JS bundler, run `nano-ui-sdl-web`'s optional helper:

```bash
source ~/.ghc-wasm/env
PKG_CONFIG_PATH=~/.nano-ui-wasi/lib/pkgconfig \
  bash nano-ui-sdl-web-0.2.0.0/scripts/build-web.sh dist-web my-app
python3 -m http.server -d dist-web 8000
```

Want a native desktop app instead? Try `nix flake init -t github:goolord/nano-ui#sdl` (SDL3) or `#rgfw` (zero-SDL RGFW).
