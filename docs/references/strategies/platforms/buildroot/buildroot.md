# Buildroot

[Buildroot](https://buildroot.org/) builds complete embedded Linux systems. The Buildroot source tree itself is the package catalog: every package is a `package/<name>/<name>.mk` makefile in that tree or in a `BR2_EXTERNAL` tree, and the project's `.config` selects which packages are built.

| Strategy  | Direct Deps | Transitive Deps | Edges | Container Scanning |
| --------- | ----------- | --------------- | ----- | ------------------ |
| show-info | ✅          | ✅              | ✅    | ❌                 |

## Requirements

Analysis is dynamic only. It runs `make` in the project directory, so the same build environment that runs `make` for the project is required (a configured Buildroot tree and the host tools Buildroot checks for). The project does not need to have been built, only configured: `make show-info` evaluates the package makefiles without compiling anything. Buildroot 2020.02 or newer is required for the `show-info` target.

## Project Discovery

A Buildroot project is a directory containing both:

- a `Makefile`, and
- a `.config` whose header comment is `# Buildroot <release> Configuration`.

This matches both in-tree builds (the Buildroot checkout itself) and out-of-tree builds (an `O=` directory, which holds a generated `Makefile` wrapper). Other Kconfig-style `.config` files, such as the kernel's, are ignored. Nothing below a discovered project directory is walked, since it holds the extracted sources and the built root filesystem of every package.

## Analysis

FOSSA CLI runs `make -s show-info` in the project directory and reads the JSON it prints. Each entry describes one package: its `type` (`target`, `host` or `rootfs`), `version`, `dependencies`, whether it is `virtual`, and which virtual packages it `provides`.

The graph closely follows how Buildroot's own `utils/generate-cyclonedx` builds its SBOM. The one difference is that virtual packages are also resolved when `provides` is missing:

- Every non-virtual `target` and `host` package becomes a dependency `buildroot+<name>$<release>#<version>`, for example `buildroot+busybox$2025.02.18#1.37.0`. `<name>` is the package as Buildroot names it (`libopenssl`, not the `openssl` virtual it provides) and `<release>` is the Buildroot release from the `.config` header.
- `rootfs` entries are filesystem image generators with no name or version and are never reported.
- Virtual packages (`openssl`, `zlib`, `skeleton`, `toolchain`) are selection points with no source of their own and are never reported. A dependency on a virtual package is rewired to the packages that provide it, so `libcurl -> openssl` is reported as `libcurl -> libopenssl`. Providers are read from `provides` when present; otherwise they are the virtual package's own non-virtual dependencies of the same type. A virtual package with no provider, such as `toolchain`, is dropped along with its edges.
- A package that no other package depends on is a direct dependency.
- Packages with no version of their own (`skeleton-init-sysv`, `initscripts`, `urandom-scripts`, ...) are defined by the Buildroot tree itself, so their revision is just the Buildroot release from the `.config` header, with no `#<version>` part, for example `buildroot+initscripts$2025.02.18`.

### Target and host packages

Only `target` packages, which are cross-compiled and installed into the image, are reported by default. `host` packages are built for the build machine and used only as build tooling (`host-gcc-final`, `host-pkgconf`, ...); the set of host packages also varies with the machine the build runs on. They are labeled as development dependencies and are included when `fossa analyze` is run with `--include-unused-deps`, in which case they appear below the target packages that need them.

## Limitations

- Package versions are taken from show-info as-is. Packages whose version is chosen in `.config` (the kernel, bootloaders, the toolchain) report that chosen version, which may be `custom` for a custom tarball or git checkout.
- Packages built with `<PKG>_OVERRIDE_SRCDIR` or from a `local` site, such as in-house packages in a `BR2_EXTERNAL` tree, are reported like any other package. Nothing in show-info marks them as first-party.
