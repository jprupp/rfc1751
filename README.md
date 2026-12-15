# RFC-1751

Convert between 128-bit bytestrings and mnemonic 12-word strings according to
RFC-1751. This library was originally written for the Haskoin project, but then
replaced by BIP-39 mnemonics there.

## Building

`nix build` builds the library and runs its tests; `nix develop` opens a shell with GHC and Cabal.
`nix flake check` runs the tests again. Stack and Cabal work as usual.
