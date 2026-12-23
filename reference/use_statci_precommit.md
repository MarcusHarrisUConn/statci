# Install a Git pre-commit hook running `statci::stat_lint_diff()`

Installs an executable `.git/hooks/pre-commit` shell hook inside a Git
repository that runs
[`stat_lint_diff()`](https://marcusharrisphd.com/statci/reference/stat_lint_diff.md)
on staged `.R`, `.Rmd`, and `.qmd` changes prior to every commit. All
paths are validated against symlink escapes and directory traversal
using internal canonical path containment checks.

## Usage

``` r
use_statci_precommit(
  path = ".",
  fail_on = c("error", "warning", "info", "fail", "warn"),
  overwrite = FALSE
)
```

## Arguments

- path:

  Root directory of a Git repository containing a `.git` directory
  (default `"."`).

- fail_on:

  Severity threshold that blocks a commit: `"error"` (default; blocks on
  error findings), `"warning"` (blocks on errors or warnings), or
  `"info"` (blocks on any finding). Also accepts report gate aliases
  `"fail"` (same as `"error"`) and `"warn"` (same as `"warning"`).

- overwrite:

  Logical; overwrite an existing `.git/hooks/pre-commit` hook? Default
  `FALSE`.

## Value

Invisibly returns the normalized path to the installed pre-commit hook
file.

## Examples

``` r
tmp <- tempfile("statci_precommit_")
dir.create(file.path(tmp, ".git", "hooks"), recursive = TRUE)
hook <- use_statci_precommit(path = tmp, fail_on = "error")
file.exists(hook)
#> [1] TRUE
unlink(tmp, recursive = TRUE)
```
