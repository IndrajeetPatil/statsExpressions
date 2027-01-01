# Changelog

## statsExpressions 2.2.2.9000

- [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md)
  no longer fails when the name of the grouping variable is `estimate`
  or contains a centrality measure, such as `group_mean`.

- [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md)
  now uses Pearson’s chi-squared tests instead of Fisher’s exact tests,
  so its *p*-values differ from earlier versions. Fisher’s exact test
  fails for many moderately large tables, while the chi-squared test
  works for tables of any size and matches the omnibus test in
  [`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md).
  Arguments in `...` are now ignored; previously they were passed to
  [`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html).
  See the function documentation for details.

- [`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md)
  now computes the Bayes factor for the Bayesian goodness-of-fit test
  (`type = "bayes"` without `y`) exactly, instead of estimating it from
  random draws. Results no longer depend on the random seed and can
  differ from earlier versions, noticeably so for tables with many
  levels or large counts, where the earlier estimate was unstable.

- [`meta_analysis()`](https://www.indrapatil.com/statsExpressions/reference/meta_analysis.md)
  with `type = "nonparametric"` now gives an informative error.
  Previously it failed with an unrelated error about a missing model
  object.

- [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md)
  now gives an error when `statistic` is missing or not one of `"t"`,
  `"f"`, `"z"`, or `"chi"`. Previously it returned malformed expressions
  for an unsupported `statistic`.

- [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
  with `type = "bayes"` now ignores additional arguments in `...`, as it
  does for robust tests. Previously they were passed to an unrelated
  frequentist test, where they could cause an error. For a given seed,
  posterior estimates can differ slightly from earlier versions if group
  levels are not in alphabetical order; Bayes factors are unchanged.

## statsExpressions 2.2.2

CRAN release: 2026-11-14

- Fixes a test failure in CRAN’s additional checks with an alternative
  BLAS (MKL). There are no user-visible changes.

## statsExpressions 2.2.1

CRAN release: 2026-10-21

- [`one_sample_test()`](https://www.indrapatil.com/statsExpressions/reference/one_sample_test.md)
  with a one-sided `alternative` now also reports a one-sided confidence
  interval for the parametric and nonparametric effect sizes. Previously
  the *p*-value was one-sided but the effect size confidence interval
  was always two-sided, unlike in
  [`two_sample_test()`](https://www.indrapatil.com/statsExpressions/reference/two_sample_test.md).

- [`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md)
  no longer fails for a test of independence when `x` or `y` has an
  empty level, either an unused factor level or one emptied by removing
  rows with missing values. Such levels are now dropped, as in
  [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md).

- For between-subjects designs (`paired = FALSE`),
  [`long_to_wide_converter()`](https://www.indrapatil.com/statsExpressions/reference/long_to_wide_converter.md)
  now drops a level of `x` whose responses are all missing. Previously
  the empty level was kept, which made robust
  [`oneway_anova()`](https://www.indrapatil.com/statsExpressions/reference/oneway_anova.md)
  and
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
  fail.

- [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md)
  no longer duplicates rows and mismatches expressions when `term`
  values repeat, as in multivariate models where each term appears once
  per response.

## statsExpressions 2.2.0

CRAN release: 2026-10-17

- New helper
  [`complete_subjects()`](https://www.indrapatil.com/statsExpressions/reference/complete_subjects.md)
  prepares long-format repeated-measures data the same way the paired
  tests do. It drops rows that cannot be paired, validates the subject
  identifier, and keeps only subjects observed in every condition.
  Packages that plot or summarize repeated-measures data (such as
  [ggstatsplot](https://www.indrapatil.com/ggstatsplot/)) can use it so
  that they work on the same observations as the statistical tests.

- Repeated-measures analyses (`paired = TRUE`) now validate the subject
  identifier via
  [`complete_subjects()`](https://www.indrapatil.com/statsExpressions/reference/complete_subjects.md),
  and thus in
  [`long_to_wide_converter()`](https://www.indrapatil.com/statsExpressions/reference/long_to_wide_converter.md),
  [`two_sample_test()`](https://www.indrapatil.com/statsExpressions/reference/two_sample_test.md),
  [`oneway_anova()`](https://www.indrapatil.com/statsExpressions/reference/oneway_anova.md),
  and
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md):

  - A subject with more than one row in a level of `x` now gives an
    informative error. Previously, depending on `type`, this produced
    list-column warnings, cryptic errors, or results that silently
    averaged or discarded the duplicated observations.
  - Rows with a missing `subject.id` are dropped. Previously they were
    treated as observations of a single shared subject.
  - Subjects without a row for every level of `x` are dropped, just like
    subjects with a missing response. Previously they were counted in
    the reported sample size, and the Bayesian two-sample test failed.
  - A row with a missing `x` value now removes only that row rather than
    every row of the subject.

- [`oneway_anova()`](https://www.indrapatil.com/statsExpressions/reference/oneway_anova.md)
  with `type = "robust"` and `paired = TRUE` now reports the correct
  Algina-Keselman-Penfield effect size and confidence interval.
  Previously the internal row identifier was treated as an extra
  condition, which inflated the estimate (e.g., 0.66 instead of 0.32 for
  `bugs_long`).

- Columns in the input data that share a name with a function argument
  or an internal variable no longer change the results. For example, a
  column named `digits` or `n.text` in
  [`add_expression_col()`](https://www.indrapatil.com/statsExpressions/reference/add_expression_col.md)
  input, a grouping variable named `digits` or `centrality` in
  [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md),
  `a` or `b` in Bayesian
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md),
  `pair` in
  [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md),
  or `es.text` in
  [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md)
  input could previously produce wrong expressions or errors.

- Functions that report a sample size no longer warn that
  `'big.mark' and 'decimal.mark' are both ','` when
  `options(OutDec = ",")` is set
  ([\#146](https://github.com/IndrajeetPatil/statsExpressions/issues/146)).

- Corrected the documentation of Bayesian correlation columns,
  missing-value counts in
  [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md),
  degrees of freedom, paired sample sizes, and adjusting p-values after
  expressions have been generated.

## statsExpressions 2.1.2

CRAN release: 2026-10-09

This patch release contains documentation fixes only; there are no
changes to computed results.

- New *Return value schema* article documenting, for each exported
  function, the full set of returned tibble columns (including the
  preformatted `expression` and `n.expression` columns) and the role of
  the internal
  [`add_expression_col()`](https://www.indrapatil.com/statsExpressions/reference/add_expression_col.md)
  engine. The shared `@returns` documentation has also been expanded to
  cover previously undocumented columns (e.g. `bf10`, `log_e_bf10`,
  `prior.scale`, `group1`/`group2`, `p.value.adj`).

- Corrected inaccurate or incomplete documentation:

  - [`meta_analysis()`](https://www.indrapatil.com/statsExpressions/reference/meta_analysis.md)
    now shows the meta-analysis test table (instead of the correlation
    one), no longer advertises a non-parametric option, and documents
    `type = "random"`.
  - [`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md)
    documents that `type = "bayes"` ignores `paired`, that
    `"nonparametric"` and `"robust"` run the parametric tests, and which
    arguments apply only to Bayesian analyses.
  - `conf.level = NULL` is no longer described as skipping confidence
    intervals.
  - [`extract_stats_type()`](https://www.indrapatil.com/statsExpressions/reference/extract_stats_type.md)
    documents its case-sensitive matching, return value, and the
    [`stats_type_switch()`](https://www.indrapatil.com/statsExpressions/reference/extract_stats_type.md)
    alias.
  - [`add_expression_col()`](https://www.indrapatil.com/statsExpressions/reference/add_expression_col.md):
    corrected the `digits` default and the descriptions of the `*.text`
    and `prior.type` arguments.
  - [`long_to_wide_converter()`](https://www.indrapatil.com/statsExpressions/reference/long_to_wide_converter.md)
    documents that, without `subject.id`, observations are always paired
    by row order.
  - [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md)
    documents that `...` is passed to
    [`fisher.test()`](https://rdrr.io/r/stats/fisher.test.html).
  - Fixed descriptions of the `bugs_long`, `iris_long`, and
    `movies_long` datasets.

- Added missing documentation for
  [`tidy_model_parameters()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_parameters.md)
  and
  [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md),
  and the
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
  and
  [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md)
  test tables in the README and the test details article.

- Raised minimum versions of several dependencies.

## statsExpressions 2.1.1

CRAN release: 2026-08-24

- Simple internal refactorings.

## statsExpressions 2.1.0

CRAN release: 2026-08-21

- The minimum supported R version is now 4.5. The project supports
  R-devel, the current R release, and the previous R release.

## statsExpressions 2.0.0

CRAN release: 2026-04-23

This major release accompanies the upcoming stable 1.0.0 release of
[ggstatsplot](https://www.indrapatil.com/ggstatsplot/), which uses
[statsExpressions](https://www.indrapatil.com/statsExpressions/) as its
statistical processing backend.

- New
  [`pairwise_contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_contingency_table.md)
  function for pairwise Fisher’s exact tests as post hoc follow-ups for
  chi-squared contingency table analyses. Includes Cramer’s *V* effect
  sizes with confidence intervals and *p*-value adjustment for multiple
  comparisons
  ([\#352](https://github.com/IndrajeetPatil/statsExpressions/issues/352)).

- New `exact` parameter to control whether exact *p*-values are computed
  for non-parametric tests
  ([\#249](https://github.com/IndrajeetPatil/statsExpressions/issues/249)).

- Fixed a warning when `options(OutDec = ",")` is set (e.g., in locales
  that use `,` as the decimal mark). Generated plotmath expressions now
  always use `.` as the decimal mark, since `,` is parsed as a list
  separator in plotmath
  ([\#146](https://github.com/IndrajeetPatil/statsExpressions/issues/146)).

## statsExpressions 1.7.4

CRAN release: 2026-04-05

- No user-facing changes (internal maintenance: dependency updates,
  CI/CD improvements).

## statsExpressions 1.7.3

CRAN release: 2026-02-05

- Maintenance release to adapt to API changes in
  [dplyr](https://dplyr.tidyverse.org) (v1.2.0) and
  [purrr](https://purrr.tidyverse.org/) (v1.2.1).

## statsExpressions 1.7.2

CRAN release: 2025-12-06

- Maintenance release to adapt to changes in easystats packages.

## statsExpressions 1.7.1

CRAN release: 2025-07-27

- Fixes *p*-values in expressions when they are exactly 0.

## statsExpressions 1.7.0

CRAN release: 2025-05-09

- Fixes
  [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md)
  to adjust to new API in easystats.

## statsExpressions 1.6.2

CRAN release: 2024-12-02

- The minimum needed R version is now bumped to `R 4.3`.

- Fixes failing tests due to changes in
  [easystats](https://easystats.github.io/easystats/) packages.

## statsExpressions 1.6.1

CRAN release: 2024-10-30

- Upgrade [easystats](https://easystats.github.io/easystats/) package
  versions to avoid user-facing warnings due to API changes upstream.

## statsExpressions 1.6.0

CRAN release: 2024-09-08

### MAJOR CHANGES

- *Test and effect size details* vignette is now available only on the
  package website
  (<https://www.indrapatil.com/statsExpressions/articles/>).

- Unused dataset has been removed: `movies_wide`.

## statsExpressions 1.5.5

CRAN release: 2024-07-05

### MAJOR CHANGES

- The package licence has been updated to an MIT license.

### MINOR CHANGES

- Updates code to fix warnings coming via updates to easystats packages.

## statsExpressions 1.5.4

CRAN release: 2024-03-20

### MAJOR CHANGES

- The cryptic but very useful parameter `k` has been renamed to `digits`
  to improve its discoverability.

- To be consistent,
  [`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md)
  gains `alternative` parameter, which defaults to two-sided alternative
  hypothesis.

## statsExpressions 1.5.3

CRAN release: 2024-01-13

- Internal changes only.

## statsExpressions 1.5.2

CRAN release: 2023-09-12

- Fixes failures on R-devel due to changes in the formula interface for
  a paired test.

## statsExpressions 1.5.1

CRAN release: 2023-05-23

### MAJOR CHANGES

- Following dependencies move from being weak to strong dependencies
  given their importance in key functions:
  [afex](https://afex.singmann.science/) and `{PMCMRplus}`.

## statsExpressions 1.5.0

CRAN release: 2023-02-19

### BREAKING CHANGES

- The minimum needed R version is now bumped to `R 4.1` because a
  critical dependency
  ([pbkrtest](https://people.math.aau.dk/~sorenh/software/pbkrtest/))
  requires this R version.

## statsExpressions 1.4.0

CRAN release: 2023-01-14

### NEW FEATURES

- All returned data frames from
  [statsExpressions](https://www.indrapatil.com/statsExpressions/) get a
  new `statsExpressions` class and a print method for this class.

### MINOR CHANGES

- [`tidy_model_parameters()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_parameters.md)
  no longer removes columns which contain only missing values.

- Wilcox tests no longer provide exact *p*-values.

## statsExpressions 1.3.6

CRAN release: 2022-12-16

- Maintenance release.

## statsExpressions 1.3.5

CRAN release: 2022-11-07

- [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md)
  gets a new `conf.level` parameter.

- Updates tests and examples to insure against removal of suggested
  packages.

## statsExpressions 1.3.4

CRAN release: 2022-10-10

- Fixes breakages due to
  [effectsize](https://easystats.github.io/effectsize/) package update.

## statsExpressions 1.3.3

CRAN release: 2022-08-11

### MINOR CHANGES

- When any of the necessary numeric column values are missing, for these
  rows
  [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md)
  now returns a `NULL` instead of an expression with empty strings.

## statsExpressions 1.3.2

CRAN release: 2022-05-20

### NEW FEATURES

- The
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
  function to carry out pairwise comparison tests for one-way designs.

### MAJOR CHANGES

- Expressions with statistical details were sometimes in a column named
  `label`, while other times in `expression` column. Now it will be
  consistently in the `expression` column.

- Additionally, glue expressions were stored parsed in some data frame
  outputs, while unparsed in others. Now it is consistently parsed.

- The `top.text` parameter has been removed from all functions. It was
  relevant only in the context of
  [ggstatsplot](https://www.indrapatil.com/ggstatsplot/) package. As
  that package no longer uses it, it is no longer necessary to retain
  it.

## statsExpressions 1.3.1

CRAN release: 2022-03-29

- Fixes breakages due to [insight](https://easystats.github.io/insight/)
  package update.

## statsExpressions 1.3.0

CRAN release: 2022-01-14

### BREAKING CHANGES

- The `format_num()` has been removed in favor of
  [`insight::format_value()`](https://easystats.github.io/insight/reference/format_value.html).

### MINOR CHANGES

- The `expr_template()` has been renamed to more informative
  [`add_expression_col()`](https://www.indrapatil.com/statsExpressions/reference/add_expression_col.md)
  function and has a different API. It returns a dataframe with the
  additional expression column instead of just the expression.

## statsExpressions 1.2.0

CRAN release: 2021-10-19

### BREAKING CHANGES

- A number of effect size estimates and their confidence intervals have
  changed due to respective changes made in
  [effectsize](https://easystats.github.io/effectsize/) package version
  `0.5` release. For full details of these changes, see:
  <https://easystats.github.io/effectsize/news/index.html>

- For the same reason, the effect size for one-way contingency table has
  changed from Cramer’s *V* to Pearson’s *C*.

### NEW FEATURES

- [`centrality_description()`](https://www.indrapatil.com/statsExpressions/reference/centrality_description.md)
  function added to describe distribution for each level of a grouping
  variable and create an expression describing a centrality measure.

- Adds new experimental function
  [`tidy_model_expressions()`](https://www.indrapatil.com/statsExpressions/reference/tidy_model_expressions.md)
  to create expressions for dataframes containing tidied results from
  regression model objects.

### MAJOR CHANGES

- Removes the redundant `bf_extractor` function. The
  `tidy_model_parameters` does the same thing.

- Exports more utility functions (`long_to_wide_converter`,
  `format_num`, `stats_type_switch`) to get rid of reliance on `ipmisc`
  package.

- To be consistent with the expressions, the dataframe for Bayesian
  analysis now also contain log of Bayes Factor values.

- The `tidy_model_effectsize()` function is no longer exported as it is
  helpful only for the internal workings of the package.

- Given that these values can be really high, the statistic values for
  non-parametric tests were shown on a log scale, but this is a highly
  non-standard practice that has caused a lot of confusion among users.
  In light of this feedback, the functions no longer return these values
  on a log scale but in a scientific notation to keep the statistical
  expressions short.

### MINOR CHANGES

- Removes `VR_dilemma` dataset, which lacked enough variation to be a
  good dataset to use in examples or tests.

## statsExpressions 1.1.0

CRAN release: 2021-05-30

### MAJOR CHANGES

- There is a new *JOSS* paper about
  [statsExpressions](https://www.indrapatil.com/statsExpressions/)
  package!! <https://joss.theoj.org/papers/10.21105/joss.03236>

- The effect size for independent trimmed means two-sample test has been
  changed from explanatory measure of effect size to AKP’s delta, which
  is easier to understand and interpret since its a robust cousin of
  Cohen’s *d*.

- `one_sample_test` and `two_sample_test` gain `alternative` argument to
  specify alternative hypothesis
  ([\#86](https://github.com/IndrajeetPatil/statsExpressions/issues/86)).

- Cohen’s *d* and Hedge’s *g* use non-pooled standard deviation.

### MINOR CHANGES

- The output dataframes now contain columns with additional information
  about how confidence intervals are computed (thanks to `effectsize`
  package).

## statsExpressions 1.0.1

CRAN release: 2021-04-13

### BREAKING CHANGES

- Retires all vestigial `expr_*` functions.

### MINOR CHANGES

- Adapts failing tests due to changes in `effectsize`.

## statsExpressions 1.0.0

CRAN release: 2021-03-11

This is the first **stable** release of
[statsExpressions](https://www.indrapatil.com/statsExpressions/)!

There is good news and there is bad news that accompanies this
milestone.

- The **bad news**: The `API` for the package has changed
  **completely**: All functions return a *dataframe*, and not an
  *expression*, as a default. The expression is contained in a list
  column in the dataframe itself. So, to salvage your functions from
  breaking, you will have to add `$expression[[1]]` to your function
  calls. For example, if you were using the function
  `expr_t_onesample()`, you will now have to specify
  `expr_t_onesample()$expression[[1]]`, so on and so forth. But, in
  general, the advice is to **not** use any of the `expr_*` functions,
  which are vestigial names for new avatars of these function and will
  be removed in future. The new names are more intuitive, e.g.,
  `expr_t_onesample()` is now called
  [`one_sample_test()`](https://www.indrapatil.com/statsExpressions/reference/one_sample_test.md),
  etc.

- The **good news**: There will not be any new changes to any of the
  current functions, except for any change necessary for maintenance or
  bug squashing. Well, to be more precise, this is true only for the
  functions that have **“stable”**
  [badge](https://lifecycle.r-lib.org/articles/stages.html).

BUG FIXES

- If the entered dataframe is `grouped`-tibble, the function internally
  ungroups this
  ([\#79](https://github.com/IndrajeetPatil/statsExpressions/issues/79)).

### MINOR CHANGES

- To reduce dependency load, `afex` has moved from `Imports` to
  `Suggests`.

## statsExpressions 0.7.1

CRAN release: 2021-02-19

### BREAKING CHANGES

- To avoid confusion among users, the trimming level for all functions
  is now changed from `tr = 0.1` to `tr = 0.2` (which is what `WRS2`
  defaults to).

### MAJOR CHANGES

- `expr_template` gains a new argument `bayesian`, which can return an
  expression for Bayesian analysis, which has a slightly different
  template. Additionally, it has changed its conventions about the
  column names it expects.

- Retires the additional caption-making functionality that was unique to
  `expr_meta_random` when `type = "parametric"`. This was the only
  context in which this feature was supported and was therefore
  inconsistent with the rest of the package API.

- Removes `tidy_model_performance` function, which is no longer used
  internally.

- Removes column containing `log` values of Bayes Factor as they are
  relevant only for expressions.

- All meta-analysis packages move from `Imports` to `Suggests` to reduce
  the installation time for the user.

- All robust tests in this package were based on trimmed means, except
  for correlation test. This has been changed: the robust correlation
  measure is now Winsorized correlation, which is based on trimming.
  Therefore, the `beta` argument has been replaced by `tr` argument.
  This should result only in minor changes in correlation coefficient
  estimates.

## statsExpressions 0.7.0

CRAN release: 2021-01-19

### BREAKING CHANGES

- To be consistent with `ggstatsplot`’s overall syntax philosophy the
  `type` argument can be used to specify which type of statistical
  approach is to be used for all functions.

  - `t_parametric`, `t_nonparametric`, `t_robust`, `t_bayes` are now
    removed in favor of a single function `two_sample_test`.

  - `expr_anova_parametric`, `expr_anova_nonparametric`,
    `expr_anova_robust`, `expr_anova_bayes` are now removed in favor of
    a single function `oneway_anova`.

- [statsExpressions](https://www.indrapatil.com/statsExpressions/) no
  longer internally relies on `tidyBF`. All Bayesian analysis is carried
  out in this package itself. This was done to make the maintenance of
  this package easier and helps with some major internal code
  refactoring. As such, all re-exported functions from `tidyBF` have
  also been removed.

BUG FIXES

- `contingency_table` ignored `ratio` argument while computing Cramer’s
  *V* for one-sample test. This is fixed.

### MAJOR CHANGES

- All non-parametric functions now use `effectsize` package to compute
  effect sizes and not `rcompanion`. This would lead to some changes in
  effect sizes and their confidence intervals reported by the respective
  functions.

- Robust one-sample test is changed from one-sample percentile bootstrap
  to bootstrap-*t* method for one-sample test, which uses trimmed mean
  like the rest of the robust functions in this package.

### MINOR CHANGES

- Package internally relies on `afex` instead of `ez` for
  within-subjects ANOVA.

- `expr_template` gains `paired` argument.

## statsExpressions 0.6.2

CRAN release: 2020-12-08

### MINOR CHANGES

- Internal refactoring to catch up with changes made to `effectsize`.
  Tests are adapted to these changes as well.

- Sample size information in expressions is pretty-formatted.

## statsExpressions 0.6.1

CRAN release: 2020-12-01

### MAJOR CHANGES

- Adds two new helper functions: `tidy_model_parameters` and
  `tidy_model_performance` to toggle between `easystats` and
  `tidymodels` naming conventions.

- Drops `broomExtra` from dependencies in favor of `parameters` +
  `performance`.

- Removes the unused and vestigial `Titanic_full` dataset.

## statsExpressions 0.6.0

CRAN release: 2020-10-30

### BREAKING CHANGES

- Removes the alias `expr_onesample_proptest`.

- The `expr_template` function retires `effsize.df` argument. Now all
  details need to be entered only in `data`.

- All meta-analyses are now carried out using `expr_meta_random` and the
  individual functions have been removed.

### MAJOR CHANGES

- All effect sizes for contingency tabs are now calculated via
  `effectsize` instead of `rcompanion`. This would lead to slight
  differences in effect sizes and their CIs but the computations will be
  faster. Additionally, the lower bound will never be negative and will
  be restricted to \[0,1\].

- `contingency_table` function has been made less robust. It now fails
  instead of returning `NULL` when it is not supposed to work. This is
  done to be consistent with the other functions in the package which
  also fail instead of returning `NULL`.

- `expr_anova_parametric` always applies sphericity correction for
  *p*-values for repeated measures ANOVA.

- `expr_anova_parametric` retires non-partial variants of effect sizes
  (eta-squared and omega-squared, i.e.) for parametric analyses.

- The *t*-test and ANOVA tests get `subject.id` argument relevant for
  repeated measures design.

### MINOR CHANGES

- Retires the vestigial `stat.title` argument. It was originally
  intended to give more info on the tests, but now the expressions
  themselves contain these details.

- For paired ANOVA designs, `partial = TRUE` is recognized by effect
  sizes.

- Retires `bias.correct` argument for contingency table analysis. It is
  rarely justifiable to use the biased version of Cramer’s *V*.

## statsExpressions 0.5.1

CRAN release: 2020-10-05

### MINOR CHANGES

- Adapts tests to changes made in the `correlation` package.

- Subtitles for correlation tests make clear the type of statistic.

- Small *p*-values (\< 0.001) are now shown in scientific format.

## statsExpressions 0.5.0

CRAN release: 2020-09-12

### MINOR CHANGES

- Adapts to changes made in `tidyBF` package.

- Re-exports
  [`correlation::correlation`](https://easystats.github.io/correlation/reference/correlation.html)
  needed for `ggstatsplot`.

- The `t_nonparametric` subtitle now clarifies whether it’s a Wilcoxon
  test or a Mann-Whitney test.

## statsExpressions 0.4.2

CRAN release: 2020-06-20

### MINOR CHANGES

- Thanks to Sarah, the package has a hexsticker. :)

- Confidence intervals for Spearman’s rho are computed using
  `correlation` instead of `rcompanion`.

- All relevant functions get rid of `messages` argument as the functions
  no longer print a message when bootstrapped CIs are used.

- The effect size measure for paired robust *t*-test is now changed to
  robust (trimmed-Winsorized) standardized difference similar to Cohen’s
  *d*.

## statsExpressions 0.4.1

CRAN release: 2020-04-22

BUG FIXES

- Major bug introduced in `0.4.0` release for `expr_anova_parametric`:
  changing `conf.level` doesn’t work and function defaults to `0.90` CIs
  ([\#32](https://github.com/IndrajeetPatil/statsExpressions/issues/32)).

### MINOR CHANGES

- Removes extra space contained in subtitles for Bayes Factor results
  ([\#31](https://github.com/IndrajeetPatil/statsExpressions/issues/31)).

## statsExpressions 0.4.0

CRAN release: 2020-04-15

### BREAKING CHANGES

- Removes the experimental `corr_objects` function.

- All Bayes Factor related functions have now moved to the new `tidyBF`
  package and are re-exported from there.

### MAJOR CHANGES

- Minimum R version bumped to `R 3.6.0`.

- Retires the internal `effsize_t_parametric` helper function in favor
  of relying functions from `effectsize`, which is now added as a
  dependency. Similarly,
  [statsExpressions](https://www.indrapatil.com/statsExpressions/) now
  relies on `effectsize` to compute effect sizes for ANOVA designs,
  instead of `sjstats`.

- For parametric *t*-tests and ANOVAs, confidence intervals for effect
  sizes are estimated using the noncentrality parameter method.
  Centrality-based methods are deprecated.

- Correlation analysis is carried out using `correlation` package, which
  is now added as a dependency.

### MINOR CHANGES

- All expressions now contain name of the statistical test carried out.

## statsExpressions 0.3.1

CRAN release: 2020-02-14

### NEW FEATURES

- Adds a new function `corr_objects` to reduce dependency load of
  `ggstatsplot`. This is an experimental function and should be avoided
  until it stabilizes.

## statsExpressions 0.3.0

CRAN release: 2020-01-29

### NEW FEATURES

- New function to carry out meta-analysis: `expr_meta_bayes`.

## statsExpressions 0.2.1

CRAN release: 2020-01-23

### NEW FEATURES

- New function to carry out meta-analysis: `expr_meta_parametric`,
  `expr_meta_robust`, `bf_meta`.

## statsExpressions 0.2.0

CRAN release: 2020-01-10

### BREAKING CHANGES

- `expr_template` function now expects two dataframes: `data` and
  `effsize.df` that contain the details needed for creating expressions
  instead of providing each individual values. This makes the function
  more friendly work with using modeling packages like `broom`.

### MINOR CHANGES

- Minor tweaks to how widehat is displayed in some of the expressions.

- Cramer’s *V* is bias-corrected by default.

## statsExpressions 0.1.3

CRAN release: 2019-12-18

### MAJOR CHANGES

- Removes `MCMCpack` from `Depends`.

- All effect size texts now contain `^` on top to signify that these are
  estimates.

## statsExpressions 0.1.2

CRAN release: 2019-12-13

### MINOR CHANGES

- Maintenance release to fix additional check issues on `CRAN`.

## statsExpressions 0.1.1

CRAN release: 2019-08-28

### MINOR CHANGES

- Fixing tests for the new release of `rcompanion` dependency.

- Minor code refactoring.

## statsExpressions 0.1.0

CRAN release: 2019-08-24

- First release of the package.
