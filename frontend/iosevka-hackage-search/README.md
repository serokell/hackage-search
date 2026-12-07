# Iosevka Hackage Search

The monospace font of the front end: a custom build of
[Iosevka](https://typeof.net/Iosevka/), subset to Latin.

There are two copies of it:

* The **flake output** `.#iosevka-hackage-search` (see `package.nix`) builds
  it from `private-build-plans.toml` here, made with the
  [Iosevka customizer](https://typeof.net/Iosevka/customizer), and subsets the
  regular and bold weights to Latin as WOFF2.
* The **committed copy** in `frontend/assets/fonts/iosevka-hackage-search-*.woff2`
  is what the front end uses: it's served from `/static/fonts/` along with the
  other fonts. Building Iosevka takes minutes, so the release doesn't build it.

To change the font, edit `private-build-plans.toml` (keeping the plan name
`IosevkaHackageSearch`, which the flake output expects), then rebuild the
committed copy:

```
nix build .#iosevka-hackage-search
install -m 644 result/*.woff2 frontend/assets/fonts/
```

The Iosevka version is that of the nixpkgs pinned in `flake.lock`, so updating
nixpkgs can change the font too; rebuild after updating it to keep the
committed copy in sync.

Iosevka is licensed under the SIL Open Font License 1.1. Its copyright and
license are kept in the metadata of the font files, which the license allows
instead of a separate license file.
