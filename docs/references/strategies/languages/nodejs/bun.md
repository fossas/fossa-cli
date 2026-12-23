# Bun

[Bun](https://bun.sh/) is a fast JavaScript runtime and package manager.
Bun uses a `bun.lock` lockfile in JSONC format (JSON with Comments).

Reference: https://bun.sh/docs/install/lockfile

## Project Discovery

Find files named `bun.lock` with a corresponding `package.json` file.

The packages that the root `package.json` lists in `"workspaces"` belong to the
Bun project, rather than being reported as separate projects. Bun 1.5.0 changed
how it reads an entry with a backslash. For a Bun project, such an entry
lists the directories that Bun 1.5.0 on macOS and Linux reads it to list, the
directories that the same entry written with `/` lists, and, as before, the
directories whose names match it as written, such as `packages\extra` for
`"packages\\*"`:

- An entry without a `/` can separate directories with backslashes, so
  `"packages\\*"` is the same as `"packages/*"`. If a backslash in it comes
  before a bracket, brace, `?`, `!`, `,`, `|`, `)`, a space or another
  backslash, every backslash in it is an escape instead.
- A backslash in any other glob escapes the next character, so
  `"apps/\\[id\\]/*"` matches `apps/[id]/web`. As in Bun, `\\b`, `\\n`, `\\r`
  and `\\t` stand for a backspace, a newline, a carriage return and a tab.
- An entry without glob syntax is a path, and its backslashes are separators,
  so `"apps/web\\admin"` is `apps/web/admin`. A `*` in it is part of the name,
  so `"apps/\\*"` lists only the directory `apps/*`.
- A glob can use `*`, `**`, `?`, brackets such as `[a-c]`, braces such as
  `{web,api}` or `{1..3}`, and extglobs such as `+(a|b)`.
- A `..` removes the directory before it, and a leading `..` leaves the root,
  so `"..\\shared"` lists the `shared` directory next to the root.
- Bun leaves out some directories that a glob matches: those that a `!` entry
  excludes, those whose `package.json` has no `"name"`, those whose name starts
  with a `.` that the glob doesn't spell out, and `node_modules`, `.git` and
  `CMakeFiles`. They are part of the
  Bun project all the same, as they are for an entry written with `/`.
- An absolute entry lists nothing.

Entries without a backslash, and the `"workspaces"` of npm, Yarn and pnpm
projects, are read as before.

## Analysis

Only `bun.lock` is used for analysis. The lockfile is in JSONC format,
meaning it may contain single-line comments (`//`), block comments (`/* */`),
and trailing commas. These are stripped before parsing.

### Lockfile Structure

The `bun.lock` file has the following top-level structure:

```jsonc
{
  "lockfileVersion": 1,
  "workspaces": {
    "": { "name": "my-project", "dependencies": {...}, "devDependencies": {...} },
    "packages/a": { "name": "pkg-a", "dependencies": {...} }
  },
  "packages": {
    "lodash": ["lodash@4.17.21", "", {}, "sha512-..."],
    "cross-spawn/which": ["which@2.0.2", "", {...}, "sha512-..."]
  }
}
```

### Workspaces

Workspace entries are keyed by their relative path from the root, with `""`
representing the root workspace. Each workspace declares its own
`dependencies`, `devDependencies`, and `optionalDependencies`.

### Packages

Package keys use a slash-delimited path for nested `node_modules`:

- `"lodash"` — top-level package
- `"cross-spawn/which"` — `which` nested under `cross-spawn`
- `"app/react"` — `react` nested under the workspace package `app`
- `"@acme/lib/@babel/core"` — scoped names count as one path segment

Bun nests a package this way when more than one version of it is installed.
The CLI resolves each dependency the way Node's `node_modules` lookup does.
It tries the parent's own nested key first, then each ancestor's, and finally
the top-level key, so every installed version is reported.

Package values are variable-length arrays depending on the resolution type:

- **npm:** `["name@version", "registry", {deps}, "integrity"]`
- **git:** `["name@git+url", {deps}, "hash", "integrity"]`
- **github:** `["name@github:user/repo#ref", {deps}, "resolved"]`
- **file:** `["name@file:path", {deps}]`
- **link:** `["name@link:path", {deps}]`
- **workspace:** `["name@workspace:path"]`

Only **npm** and **git/github** packages are included in the dependency graph.
File, link, workspace, root, and module resolutions are excluded.

### Environment Labeling

- Dependencies declared in `devDependencies` of any workspace are labeled as development dependencies.
- Dependencies declared in `dependencies` or `optionalDependencies` of any workspace are labeled as production dependencies.
- Transitive dependencies inherit the environments of the dependencies that pull them in.
- When the same package appears in both `dependencies` and `devDependencies` across
  different workspaces, both environments are recorded on a single graph vertex
  (environments accumulate rather than creating duplicate entries).
