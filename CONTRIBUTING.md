# Contributing to gcamabatement

Thank you for your interest in improving gcamabatement. Bug reports, questions,
suggestions and code are all welcome.

## Reporting a problem or asking a question

Open an issue at <https://github.com/puneetkmbj/gcamabatement/issues>. Please include:

- what you ran and what you expected to happen;
- the error message or the chart you got;
- your GCAM version and the output of `sessionInfo()`;
- the query names in your project file (`names(project[[1]])`), if the problem
  is about missing or unrecognised queries.

Please do not attach GCAM project files that contain unpublished or confidential
results. A small example built from `example_project()`, or a description of the
query structure, is usually enough to reproduce a problem.

## Contributing code

1. Fork the repository and create a branch for your change.
2. Install the development dependencies:
   ```r
   install.packages(c("devtools", "testthat", "shiny"))
   devtools::install_github("JGCRI/rgcam")
   ```
3. Make your change, and add or update tests in `tests/testthat/`.
4. Run the tests and the package check:
   ```r
   devtools::test()
   devtools::check()
   ```
5. If you change how a wedge is calculated, update `METHODOLOGY.md` and the
   table in `README.md` so the documentation matches the code.
6. Open a pull request describing what changed and why.

Every sector's wedges must still add up to its change in emissions, and all
wedges to the difference between the two scenarios. The tests check this.

## Code of conduct

This project follows a [code of conduct](CODE_OF_CONDUCT.md). By taking part you
agree to abide by it.
