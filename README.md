# Hackage Search

[Hackage Search](https://hackage-search.serokell.io/) finds lines of code that
match a regular expression in the latest version of every package on
[Hackage](https://hackage.haskell.org/).

## Queries

A query is a regular expression in the syntax of Rust's
[`regex`](https://docs.rs/regex/) crate, the same as in
[ripgrep](https://github.com/BurntSushi/ripgrep). Its documentation has the
[full syntax reference](https://docs.rs/regex/1/regex/#syntax). A match can't
span more than one line.

For ideas, see the [query examples](https://github.com/serokell/hackage-search/wiki/Query-Examples)
on the wiki. If you've written a query that others might find useful, please
add it there.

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
