# Hackage Search

## Build

```
nix build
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
