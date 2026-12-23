## `fossa release-group report attribution`

`fossa release-group report attribution` generates an attribution report for one release of a FOSSA release group and prints it to stdout, like [`fossa report attribution`](../report.md) does for a project.

If FOSSA is still scanning any of the release's projects, the command waits for them to finish. If a project's scan failed, the command stops and names the project.

## Options

Argument              | Required | Description
----------------------|----------|--------------------------------------------------------------------------------------------------------------------------------------
`--config` / `-c`     | No       | The path to your `.fossa.yml`.
`--title` / `-t`      | Yes      | The name of your FOSSA release group.
`--release` / `-r`    | Yes      | The name of the release within your FOSSA release group.
`--format`            | Yes      | The format of the report. It accepts the [same formats as `fossa report`](../report.md#specifying-a-report-format).
`--timeout`           | No       | The maximum number of seconds to wait for the scans and the report. Defaults to 3600 (1 hour).

> NOTE: You can set the title and release in the `releaseGroup` section of your [`.fossa.yml`](../../files/fossa-yml.md#releasegroup) instead. CLI options take precedence.

> NOTE: This command requires a `Full Access` API token.

## Example

```bash
fossa release-group report attribution --title example-release-group --release example-release --format json > report.json
```
