# Changelog

## 0.1.6 (unreleased)

### Changed
- Depends only on `base` and `bytestring`: `cereal` and `vector` are replaced by a few lines of
  plain code, and the test suite no longer lists `QuickCheck` or `vector`.

## 0.1.5 - 2026-12-15

### Changed
- Builds with `-Wall -Wcompat`, with no warnings.
- `flake.nix`: the package and a development shell.
- The test suite is named `spec`, with the edge cases as examples.
