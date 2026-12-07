{ pkgs
, servant-prometheus
, hc ? "ghc910"
, rev ? "dev"
}:

let

  haskellPackages =
    pkgs.haskell.packages.${hc}.override {
      overrides = self: super: {
        servant-prometheus = servant-prometheus hc;
      };
    };

  ghcWithPackages =
    haskellPackages.ghcWithPackages (p: [
      p.async
      p.servant-server
      p.servant-blaze
      p.http-client-tls
      p.prometheus-client
      p.prometheus-metrics-ghc
      p.tar
      p.unix
      p.uuid
      p.unagi-chan
      p.servant-prometheus
    ]);

  backendInputs = [
    ghcWithPackages
    pkgs.cabal-install
    pkgs.git
    pkgs.zlib
    pkgs.pkg-config
  ];

  frontendInputs = [
    ghcWithPackages /* for the build script */
    pkgs.typescript
    pkgs.closurecompiler
    pkgs.sass
  ];

  # For the WebAssembly build of frontend/highlight. The Rust toolchain of
  # nixpkgs has the standard library for wasm32 but not its linker.
  highlightInputs = [
    pkgs.lld
    pkgs.binaryen
  ];

  shellInputs = [
    pkgs.haskellPackages.html-validator-cli
    pkgs.ghcid
    pkgs.cargo
    pkgs.rustc
  ] ++
  (if pkgs.stdenv.isLinux then [pkgs.inotify-tools] else []);

  LOCALE_ARCHIVE =
    if pkgs.stdenv.isLinux
    then "${pkgs.glibcLocales}/lib/locale/locale-archive"
    else "";
in

rec {

  # In-memory search engine, linked into hackage-search as a static library
  core =
    pkgs.rustPlatform.buildRustPackage {
      pname = "hackage-search-core";
      version = "0.1.0";
      src = ./backend/core;
      cargoLock.lockFile = ./backend/core/Cargo.lock;
    };

  download =
    pkgs.stdenv.mkDerivation rec {
      name = "hackage-download";
      src = ./backend;
      buildCommand = ''
        mkdir -p "$out/bin"
        mkdir backend-build-artifacts
        ghc "$src/Download.hs" \
          -outputdir backend-build-artifacts \
          -o "$out/bin/hackage-download" \
          -Wall -threaded -O2 -with-rtsopts="-N"
      '';
      buildInputs = backendInputs;
      inherit LOCALE_ARCHIVE;
    };

  search =
    pkgs.stdenv.mkDerivation rec {
      name = "hackage-search";
      src = ./backend;
      buildCommand = ''
        mkdir -p "$out/bin"
        mkdir backend-build-artifacts
        ghc "$src/Search.hs" \
          -outputdir backend-build-artifacts \
          -o "$out/bin/hackage-search" \
          -Wall -threaded -O2 -with-rtsopts="-N" \
          -L"${core}/lib" -lhackage_search_core
      '';
      buildInputs = backendInputs;
      inherit LOCALE_ARCHIVE;
    };

  # The monospace font of the front end, not part of the release. See
  # frontend/iosevka-hackage-search/README.md
  iosevka-hackage-search =
    let
      iosevka = pkgs.iosevka.override {
        set = "HackageSearch";
        privateBuildPlan = builtins.readFile ./frontend/iosevka-hackage-search/private-build-plans.toml;
      };
      python = pkgs.python3.withPackages (p: [ p.fonttools p.brotli ]);
      # The "latin" subset of Google Fonts, and the symbols of UnicodeSyntax
      # (reservedSymsFM and the quotes in GHC/Parser/Lexer.x): ← → ⇒ ∀ ∷ ⊸ ★
      # ⟦ ⟧ ⤙ ⤚ ⤛ ⤜ ⦇ ⦈
      latin = "U+0000-00FF,U+0131,U+0152-0153,U+02BB-02BC,U+02C6,U+02DA,U+02DC,U+0304,U+0308,U+0329,U+2000-206F,U+20AC,U+2122,U+2191,U+2193,U+2212,U+2215,U+FEFF,U+FFFD";
      unicode-syntax = "U+2190,U+2192,U+21D2,U+2200,U+2237,U+22B8,U+2605,U+27E6-27E7,U+2919-291C,U+2987-2988";
    in
    pkgs.runCommand "iosevka-hackage-search" { nativeBuildInputs = [ python ]; } ''
      mkdir -p "$out"
      for weight in Regular Bold; do
        # Keeps the copyright and license (name IDs 0, 13, 14), as the OFL
        # requires them to come with the font.
        pyftsubset "${iosevka}/share/fonts/truetype/IosevkaHackageSearch-$weight.ttf" \
          --unicodes="${latin},${unicode-syntax}" \
          --name-IDs=0,1,2,3,4,5,6,13,14 \
          --flavor=woff2 \
          --output-file="$out/iosevka-hackage-search-''${weight,,}.woff2"
      done
    '';

  # Syntax highlighting of the search field, loaded by the front end. Its
  # parser must be the backend's, see Note [Parser setup] in
  # frontend/highlight/src/lib.rs
  highlight =
    let
      regex-syntax = lockFile:
        (pkgs.lib.findFirst (p: p.name == "regex-syntax") null
          (builtins.fromTOML (builtins.readFile lockFile)).package).version;
      frontend-version = regex-syntax ./frontend/highlight/Cargo.lock;
      backend-version = regex-syntax ./backend/core/Cargo.lock;
    in
    assert pkgs.lib.assertMsg (frontend-version == backend-version)
      "regex-syntax ${frontend-version} in frontend/highlight differs from ${backend-version} in backend/core";
    pkgs.rustPlatform.buildRustPackage {
      pname = "regex-highlight";
      version = "0.1.0";
      src = ./frontend/highlight;
      cargoLock.lockFile = ./frontend/highlight/Cargo.lock;
      nativeBuildInputs = highlightInputs;
      # The tests are run natively by the default check phase.
      buildPhase = ''
        runHook preBuild
        cargo build --release --frozen --target wasm32-unknown-unknown
        runHook postBuild
      '';
      installPhase = ''
        runHook preInstall
        mkdir -p "$out"
        wasm-opt -Oz \
          target/wasm32-unknown-unknown/release/regex_highlight.wasm \
          -o "$out/regex-highlight.wasm"
        runHook postInstall
      '';
    };

  frontend =
    pkgs.stdenv.mkDerivation rec {
      name = "hackage-search-frontend";
      src = ./frontend;
      buildCommand = ''
        mkdir -p "$out/html"
        runghc "$src/Build.hs" \
          --src "$src" \
          --out "$out/html/index.html" \
          --rev "${rev}"
        cp "$src/favicon.svg" "$out/html/favicon.svg"
        cp "${highlight}/regex-highlight.wasm" "$out/html/regex-highlight.wasm"
        mkdir -p "$out/fonts"
        cp -r "$src/assets/fonts" "$out/"
      '';
      buildInputs = frontendInputs;
      inherit LOCALE_ARCHIVE;
    };

  shellExtraInputs = backendInputs ++ frontendInputs ++ highlightInputs ++ shellInputs;
}
