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

The search backend links against a Rust static library in `backend/core`:

```
nix develop -c $SHELL
cd backend
cargo build --release --manifest-path core/Cargo.toml
ghc Search.hs -threaded -O2 -Lcore/target/release -lhackage_search_core
```
