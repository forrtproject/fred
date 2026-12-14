# Contributing to FReD

For questions, bug reports and suggestions, start by checking the [open
issues](https://github.com/forrtproject/fred/issues). For a bug, include
a small reproducible example, the result you expected, the result you
saw and the output of
[`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html). Mention the
data version and whether you worked offline. Report errors in the
underlying records to
[FReD-data](https://github.com/forrtproject/FReD-data/issues).

Please follow the [FORRT Code of Conduct](https://forrt.org/coc/) and
[FORRT contribution
guidelines](https://github.com/forrtproject/forrtproject.github.io/blob/HEAD/CONTRIBUTING.md).
Review and verify any AI-assisted code, prose and references yourself.

## Proposing a change

1.  Discuss new statistical methods or changes to outcome definitions in
    an issue first. Include a reference and an example of how the
    results change.
2.  Create a branch from `main`. From the package directory in R, run
    `devtools::install_deps(dependencies = TRUE)` and
    [`devtools::load_all()`](https://devtools.r-lib.org/reference/load_all.html).
3.  Add a test for changed behaviour. Edit function documentation in the
    roxygen comments in `R/` and run
    [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
    to update the help files.
4.  Add yourself to `Authors@R` in
    [DESCRIPTION](https://forrt.org/fred/DESCRIPTION) with role `"ctb"`
    for a minor contribution or `"aut"` for a substantial or conceptual
    contribution. For example, use
    `person("Alex", "Smith", role = "ctb")`. Include your ORCID if you
    have one.
5.  Run
    [`devtools::test()`](https://devtools.r-lib.org/reference/test.html)
    and
    [`devtools::check()`](https://devtools.r-lib.org/reference/check.html).
    Open a pull request against `main`, link the relevant issue and
    describe the change and how you tested it.
