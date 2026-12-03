# Vendored Haskell packages

This package is vendored (checked-in source, referenced from
`cabal.project.common` via `packages:`) because upstream is unmaintained and
does not support newer GHC versions.

| Package | Source | Pinned commit | Local changes |
| --- | --- | --- | --- |
| lzma-conduit | alphaHeavy/lzma-conduit | `d3bde58` (master, 2025) | `bytestring < 0.13`, `transformers < 0.7` |

Upstream status: the last hackage release (1.2.3) bounds `bytestring < 0.12`,
and master still does, which conflicts with the bytestring boot library shipped
by GHC >= 9.10. The cabal file declares `tested-with: GHC==9.10.1`, but that
bound makes 9.10 unbuildable as published. No branch, fork or open PR carries
the fix, which is why this package is vendored rather than pinned via
`source-repository-package`.

The nested `.git` directory was removed; this is a plain source tree. Remove it
if/when upstream releases compatible bounds.

codec-rpm is **not** vendored: the fossas fork carries the bounds GHC 9.10
needs, so it is referenced from `cabal.project.common` as a
`source-repository-package` instead.
