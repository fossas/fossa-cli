# Vendored Haskell packages

These packages are vendored (checked-in source, referenced from
`cabal.project.common` via `packages:`) because upstream is unmaintained and
does not support newer GHC versions.

| Package       | Source                                     | Pinned commit                          | Local changes                          |
| ------------- | ------------------------------------------ | -------------------------------------- | -------------------------------------- |
| codec-rpm     | fossas fork of weldr/codec-rpm             | `55e6cc0` (tag on fork, "Bump bounds for 9.8") | `text < 2.2`, `bytestring < 0.13`     |
| lzma-conduit  | alphaHeavy/lzma-conduit                    | `d3bde58` (master, 2025)               | `bytestring < 0.13`, `transformers < 0.7` |

Upstream status:

- codec-rpm: last hackage release 0.2.3 (2018); the fix we need is
  https://github.com/weldr/codec-rpm/pull/40 (unreleased).
- lzma-conduit: last hackage release 1.2.3 bounds `bytestring < 0.12`, which
  conflicts with the bytestring boot library shipped by GHC >= 9.10.

The nested `.git` directories were removed; these are plain source trees.
Remove the vendored packages if/when upstream releases compatible versions.
