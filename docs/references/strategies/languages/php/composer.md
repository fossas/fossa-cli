# Composer Analysis

When developing in PHP, [composer](https://getcomposer.org/) is commonly used to manage dependencies.

| Strategy      | Direct Deps        | Transitive Deps          | Edges              | Classifies Dev Dependencies | Container Scanning |
| ------------- | ------------------ | ------------------ | ------------------ | --------------------------- | --------------------------------- |
| composer.lock | :white_check_mark: | :white_check_mark: | :white_check_mark: | :white_check_mark:          | :white_check_mark:                |

## Project Discovery

Find a file named `composer.lock`.

## Analysis

1. Parse `composer.lock` to identify direct and transitive dependencies.

Composer's [platform packages](https://getcomposer.org/doc/01-basic-usage.md#platform-packages) (`php`, `php-*`, `hhvm`, `ext-*`, `lib-*`, `composer`, `composer-plugin-api` and `composer-runtime-api`) are provided by the environment Composer runs in, so they are not reported as dependencies.

Composer has two directives, [`provide`](https://getcomposer.org/doc/04-schema.md#provide) and [`replace`](https://getcomposer.org/doc/04-schema.md#replace). Either one lets a package satisfy a requirement for a different package name. When a package requires a name that another package provides or replaces:

- If the name has its own entry in `composer.lock`, the requiring package is linked to that entry.
- If it doesn't, the requiring package is linked to the packages that provide or replace the name. The name itself is not reported as a dependency.
- If no package in `composer.lock` provides or replaces the name, it is not reported. This happens when the project's own `composer.json` replaces it.

For example, `laravel/sanctum` requires `illuminate/support`, and `laravel/framework` replaces `illuminate/support`. If `illuminate/support` has no entry in `composer.lock`, `laravel/sanctum` is linked to `laravel/framework`.

## Example 

1. Execute `composer init` to create a new project or create `composer.json` manually:

Example composer.json:
```json
{
    "name": "fossa/php-project",
    "description": "example php project",
    "require": {
        "michelf/php-markdown": "^1.9"
    },
    "require-dev": {
        "webmozart/assert": "^1.10"
    },
    "authors": [
        {
            "name": "Megh",
            "email": "megh@fossa.com"
        }
    ]
}
```

3. Execute `composer update` to install and pin dependencies - this will create (or modify) the `composer.lock` file.
4. Execute `fossa analyze -o` on the project to print analyzed dependency graphing (this will not upload any analysis to any endpoint)

## FAQ

### How do I *only perform analysis* for the composer?

You can explicitly specify an analysis target in `.fossa.yml` file. The example below will exclude all analysis targets except for the composer. 

```yaml
# .fossa.yml 

version: 3
targets:
  only:
    - type: composer
```