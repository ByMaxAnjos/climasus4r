# Contributing to climasus4r

Contributions are welcome: bug reports, feature requests, documentation, translations and code.
Please follow our [Code of Conduct](CODE_OF_CONDUCT.md).

## Reporting issues and getting support

Open an issue at <https://github.com/ByMaxAnjos/climasus4r/issues>. For bugs, include a minimal
reproducible example, the output of `sessionInfo()`, and the health system, state and years used.
Usage questions are welcome in the issue tracker too. Issues may be written in English, Portuguese
or Spanish.

## Proposing changes

1. For larger changes, open an issue first to discuss the approach.
2. Fork the repository and create a branch from `master`.
3. Add or update tests in `tests/testthat/`, and describe user-facing changes in `NEWS.md`.
4. Run `devtools::document()` and `devtools::check()`.
5. Open a pull request. The R-CMD-check workflow must pass before it is merged.

The [contributing guide](vignettes-en/contributing.Rmd) describes community roles and workflow in
more detail.
