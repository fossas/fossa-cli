# Pnpm

[Pnpm](https://pnpm.io/) is a fast, disk space-efficient package manager.
Unlike npm and yarn, pnpm uses symbolic links to create a nested structure
of dependencies.

## Project Discovery

Find files named `pnpm-lock.yaml` with a corresponding `package.json` file.

## Analysis

Only `pnpm-lock.yaml` is used for analysis. CLI will parse and use the following fields.
in `pnpm-lock.yaml` to analyze the dependency graph.

- `importers`
  - `[importersKey]`
    - `dependencies`: list of direct dependencies
    - `devDependencies`: list of development dependencies

- `packages`
  - `[packagesKey]`
    - `resolution`: infer git URL, git commit, or package source URL.
    - `dependencies`: list of transitive dependencies
    - `peerDependencies`: list of peer dependencies (will be treated like any other dependency)
    - `dev`: to infer if this is used dependency or not. If the value is `true` by default CLI will not include this in the final analysis.

> 📘 Important Note
>
> The `importers` section is the source of direct dependencies. By default every
> importer's dependencies are merged into one result for the whole workspace. To
> report on a single workspace member, select it as a build target — see
> [Workspace Build Targets](#workspace-build-targets) below.

An example is provided below:

```yml
lockfileVersion: 5.4

importers:
  .:
    specifiers:
      some-pkg: https://some-url/pkg.tar.gz
      react: '*'
      my-local-pkg: file:../libs/my-local-pkg
    dependencies:
      some-pkg: '@some-url/pkg.tar.gz'
      my-local-pkg: file:../libs/my-local-pkg
    devDependencies:
      react: 18.1.0

  # workspace project in packages/some-ws-pkg directory from root.
  packages/some-ws-pkg:
    specifiers:
      commander: 9.2.0
    dependencies:
      commander: 9.2.0

packages:
    '@some-url/pkg.tar.gz':
        resolution: {tarball: https://some-url/pkg.tar.gz}
        name: some-pkg
        version: 1.0.0
        engines: {node: '>=4.0.0'}
        dev: false

    file:../libs/my-local-pkg:
        resolution: {directory: "../libs/my-local-pkg", type: directory}
        name: unifier
        version: 1.0.0
        dependencies:
            loose-envify: 1.4.0
        engines: {node: '>=4.0.0'}
        dev: false

    /commander/9.2.0:
        resolution: {integrity: sha512-e2i4wANQiSXgnrBlIatyHtP1odfUp0BbV5Y5nEGbxtIrStkEOAAzCUirvLBNXHLr7kwLvJl6V+4V3XV9x7Wd9w==}
        engines: {node: ^12.20.0 || >=14}
        dev: false

    /react/18.1.0:
        resolution: {integrity: sha512-4oL8ivCz5ZEPyclFQXaNksK3adutVS8l2xzZU0cqEFrE9Sb7fC0EFK5uEk74wIreL1DERyjvsU915j1pcT2uEQ==}
        engines: {node: '>=0.10.0'}
        dependencies:
            loose-envify: 1.4.0
        dev: true

    /loose-envify/1.4.0:
        resolution: {integrity: sha512-lyuxPGr/Wfhrlem2CL/UcnUc1zcqKAImBDzukY7Y5F/yQiNdko6+fRLevlw1HgMySw7f611UIY408EtxRSoK3Q==}
        hasBin: true
        dependencies:
            js-tokens: 4.0.0
        dev: false

    /js-tokens/4.0.0:
        resolution: {integrity: sha512-RdJUflcE3cUzKiMqQgsCu06FPu9UdIJO0beYbPhHN4k6apgJtifcoCtT9bcxOpYBtpD2kCM6Sbzg4CausW/PKQ==}
        dev: true

```

* If the dependency was resolved using git (`resolution` will have `type: git` attribute),
FOSSA will use provided `repo` and `commit` attribute to analyze this dependency.

```yaml
    # FOSSA will use `commit` and `repo` to analyze the this dependency.
    github.com/Marak/colors.js/6bc50e79eeaa1d87369bb3e7e608ebed18c5cf26:
      resolution: {commit: 6bc50e79eeaa1d87369bb3e7e608ebed18c5cf26, repo: git+ssh://git@github.com/Marak/colors.js, type: git}
      name: colors
      version: 1.4.44-liberty-2
      engines: {node: '>=0.1.90'}
      dev: false
```

* If the dependency was resolved using tarball (`resolution` will have `tarball` attribute)
FOSSA will use provided URL address to download and analyze this dependency. The exception is a
package from a named registry. Its key has the registry name before the version, such as
`is-positive@gh:1.0.0`. pnpm writes a tarball URL for every `gh:` package. FOSSA reports such a
package as an npm dependency of that name and version.

```yaml
    # FOSSA will analyze lodash from the tarball URL.
    '@some-url/pkg.tar.gz':
        resolution: {tarball: https://some-url/pkg.tar.gz}
        name: some-pkg
        version: 1.0.0
        engines: {node: '>=4.0.0'}
        dev: false
```

* If the dependency was resolved using the local directory (`resolution` will have the `type: directory` attribute),
FOSSA will not analyze this dependency. Local dependency's transitive dependencies will be analyzed,
and they will be promoted in place of local dependency.

```yaml
    # FOSSA will not analyze this dependency,
    # But FOSSA will analyze its transitive dependency (if they are not sourced from the local directory)
    #
    # FOSSA will promote loose-envify of 1.4.0 in place of unifier.
    file:../libs/my-local-pkg:
        resolution: {directory: "../libs/my-local-pkg", type: directory}
        name: unifier
        version: 1.0.0
        dependencies:
            loose-envify: 1.4.0
        engines: {node: '>=4.0.0'}
        dev: false
```

* If the dependency was resolved using registry resolver, FOSSA will use the registry to analyze the dependency.
CLI will infer the package name and version using `/${dependencyName}/${dependencyVersion}` scheme from the package's key.

```yaml
    # Resolves to npm dependency: commander with 9.2.0 version
    /commander/9.2.0:
        resolution: {integrity: sha512-e2i4wANQiSXgnrBlIatyHtP1odfUp0BbV5Y5nEGbxtIrStkEOAAzCUirvLBNXHLr7kwLvJl6V+4V3XV9x7Wd9w==}
        engines: {node: ^12.20.0 || >=14}
        dev: false
```

* A package resolved through a [named registry](https://github.com/pnpm/pnpm/releases/tag/v11.20.0) (pnpm 11.20 and later), such as
`"is-positive": "npmjs:^1.0.0"`, is keyed `${dependencyName}@${registryName}:${dependencyVersion}` and referred to as
`${registryName}:${dependencyVersion}`. CLI reports it as an npm dependency of that name and version, without the registry name.

```yaml
    # Resolves to npm dependency: is-positive with 1.0.0 version
    is-positive@npmjs:1.0.0:
        resolution: {integrity: sha512-xxzPGZ4P2uN6rROUa5N9Z7zTX6ERuE0hs6GUOc/cKBLF2NqKc16UwqHMt3tFg4CO6EBTE5UecUasg+3jZx3Ckg==}
        engines: {node: '>=0.10.0'}
```

* If the dependency is a registry package published with platform variants (pnpm 12.18 to 12.22 record it with a
`type: variations` resolution that lists one archive per platform), FOSSA will analyze it as the registry package
named by the package's key, whichever platform's archive an install would use.

```yaml
    # Resolves to npm dependency: @fixture/variant-cli with 4.0.0 version
    '@fixture/variant-cli@4.0.0':
      resolution:
        type: variations
        variants:
          - resolution: {integrity: sha512-8FU+...}
            targets:
              - any: true
          - resolution: {integrity: sha512-cs8z...}
            targets:
              - cpu: x64
                os: linux
```

* A platform variant whose dependencies differ from those of the package's own archive has a snapshot of its own,
keyed `<name>@<version>/variants/<tag>`. FOSSA does not pick the variant a particular platform installs: it reports
the package's dependencies as those of its own snapshot plus those of every variant's snapshot. This may report a
dependency that only another platform installs.

```yaml
snapshots:
  # @fixture/variant-deps is reported with both ms and is-negative as dependencies
  '@fixture/variant-deps@1.0.0':
    dependencies:
      ms: 2.1.3
  '@fixture/variant-deps@1.0.0/variants/linux-x64+linux-x64-musl':
    dependencies:
      is-negative: 2.1.0
```

* Peer dependencies will be included in the analysis (they are treated like any other dependency).
* Pnpm workspaces are supported.
* Development dependencies (`dev: true`) are ignored by default from analysis. To include them in the analysis, execute CLI with `--include-unused` flag e.g. `fossa analyze --include-unused`.
* Optional dependencies are included in the analysis by default. They can be ignored in FOSSA UI.
* A Rust tool that pnpm 12.29+ builds from crates.io (`"cargo-fixit": "crate:cargo-fixit@0.1.15"` in `devDependencies`, locked as `cargo-fixit@crate:0.1.15`) is reported as the Cargo crate it is built from, `cargo+cargo-fixit$0.1.15`, in the development environment. The crates its own `Cargo.lock` pins are not recorded in `pnpm-lock.yaml`, so they are not reported. Prebuilt tools (`aqua:`, `gh-release:`) and runtimes (`runtime:`) are not reported.
* `fossa-cli` supports lockFileVersion: 4.x, 5.x, 6.x, 7.x, 8.x, and 9.x.

### Workspace Build Targets

Each workspace member, and the workspace root, is exposed as an individual build
target. A workspace named `my-workspace` whose `pnpm-workspace.yaml` lists
`browser` and `server` produces:

```
pnpm@./:my-workspace
pnpm@./:browser
pnpm@./:server
```

A target's name is that package's `name` from its `package.json`, so a member
named `@acme/browser` is selected as `pnpm@./:@acme/browser`. Run
`fossa list-targets` to see the exact names.

Every workspace member and the root need a `name` in `package.json`. If any
package is unnamed, no build targets are offered: `fossa list-targets` shows a bare `pnpm@./`, the whole workspace is
analyzed as a single unit, and a warning lists the files that need a `name` to enable per-member targets. A root that is `private: true`
can carry any name; it is never published.

Selecting a subset reports only those members' dependencies:

```bash
fossa analyze --only-target 'pnpm@./:browser'
```

The same selection in `.fossa.yml`:

```yaml
version: 3
targets:
  only:
    - type: pnpm
      path: ./
      target: browser
```

When a selected member depends on a sibling member through the
[workspace protocol](https://pnpm.io/workspaces#workspace-protocol), pnpm records
that in the lockfile as `version: link:<path>`. The sibling's own dependencies
are part of the selected member's result, because the selected member depends on
them. Links declared in `dependencies`, `devDependencies`, and
`optionalDependencies` are followed transitively. Dependencies reached only through a
workspace's development dependency remain development dependencies; a package
reached through both production and development paths carries both environments.
Peer resolution contexts are kept separate while following the graph, so a
selected member uses its own resolved peer versions.

With no target filtering, all targets are selected and every member's
dependencies are included.

### Included workspace settings

pnpm 12.15 and later let `pnpm-workspace.yaml` move settings into other files
with `include`:

```yaml
include:
  ./config/workspace.yaml: [packages]
  ./config/catalog.yaml: [catalog]
```

`fossa-cli` reads `packages` and the catalogs from the local files listed under
`include` (those written as `./` or `../` paths) as if they were written in
`pnpm-workspace.yaml`, so their members are part of the workspace rather than
separate projects. As in pnpm, the globs in an included file's `packages`, such
as `'../packages/*'`, are measured from that file's directory. An
include that names a config dependency instead of a file is skipped: its
settings are only available once pnpm has installed it, and pnpm never lets one
define `packages`. As for members listed in `pnpm-workspace.yaml` itself, a
member under a directory `fossa-cli` skips by default, such as `examples/`, is
left out unless you pass `--without-default-filters`.

### Globs fossa-cli cannot match

`fossa-cli` matches `packages` globs with `*` and `**` only. A member that only
a glob with braces, character classes or `?` matches, such as `packages/a` for
`packages/{a,b}`, has no build target, so no target filter can leave it out: its
dependencies are always reported in the pnpm project, and it is also reported
as its own npm project.

> 📘 Note
>
> A pnpm workspace is one FOSSA project rooted at the workspace root, and stays
> one project no matter which targets are selected — build targets scope what
> that project reports rather than splitting it into several projects. Running
> `fossa analyze` from inside a member's directory is not a way to scope a scan:
> without the lockfile in scope, analysis falls back to the
> [package.json strategy](packagejson.md) and its partial graph.

### Catalogs

pnpm [catalogs](https://pnpm.io/catalogs) (introduced in pnpm 9.5) are supported.
When `catalog:` or `catalog:<name>` specifiers are used in `package.json`,
the resolved versions from `pnpm-lock.yaml` are used for analysis.
No additional configuration is needed.

When no lockfile is in scope, the [package.json fallback](packagejson.md#workspace-references)
looks for the nearest `pnpm-workspace.yaml` in the package directory or its
parents. It expands default and named catalog references into their declared
versions or ranges. This includes scans started inside a member directory.
For exact resolved versions and transitive dependencies, analyze from the
workspace root with its lockfile.


# F.A.Q

### How do I perform analysis only for pnpm projects?

You can explicitly specify an analysis target in `.fossa.yml` file. The example below will exclude all analysis targets except for pnpm.

```yaml
# .fossa.yml

version: 3
targets:
  only:
    - type: pnpm
```
