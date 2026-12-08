# Hackage Search

## Build

```
nix build
```

## Run locally

Download a few packages from Hackage (`--limit` is the number of packages to
download, on top of those already on disk), then serve them at
http://localhost:8080:

```
mkdir -p ~/hackage-data
nix build
./result/bin/hackage-download --hackage ~/hackage-data --limit 50
./result/bin/hackage-search --port 8080 --hackage ~/hackage-data --frontend result/html --fonts result/fonts
```

## Development

```
nix develop -c $SHELL
cd frontend
tsc --noEmit -w
```

The search field shows the structure of the pattern, parsed by a WebAssembly
module in `frontend/highlight` with the same parser as the backend. `nix build`
puts it next to `index.html`, where the page loads it from.

```
nix develop -c $SHELL
cd frontend/highlight
cargo test
cargo build --release --target wasm32-unknown-unknown
```

The search backend links against a Rust static library in `backend/core`:

```
nix develop -c $SHELL
cd backend
cargo build --release --manifest-path core/Cargo.toml
ghc Search.hs -threaded -O2 -Lcore/target/release -lhackage_search_core
```
