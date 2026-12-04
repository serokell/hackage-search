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
        mkdir -p "$out/fonts"
        cp -r "$src/assets/fonts" "$out/"
      '';
      buildInputs = frontendInputs;
      inherit LOCALE_ARCHIVE;
    };

  shellExtraInputs = backendInputs ++ frontendInputs ++ shellInputs;
}
