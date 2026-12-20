# Pairwise contingency table analyses

Pairwise Pearson's chi-squared tests as post hoc tests for contingency
table analyses, with effect sizes (Cramer's *V*) and *p*-value
adjustment for multiple comparisons.

## Usage

``` r
pairwise_contingency_table(
  data,
  x,
  y,
  counts = NULL,
  p.adjust.method = "holm",
  digits = 2L,
  conf.level = 0.95,
  alternative = "two.sided",
  ...
)
```

## Arguments

- data:

  A data frame (or a tibble) from which variables specified are to be
  taken. Other data types (e.g., matrix, table, array, etc.) will
  **not** be accepted. Additionally, grouped data frames from `{dplyr}`
  should be ungrouped before they are entered as `data`.

- x:

  The variable to use as the **rows** in the contingency table.

- y:

  The variable to use as the **columns** in the contingency table.
  Default is `NULL`. If `NULL`, one-sample proportion test (a goodness
  of fit test) will be run for the `x` variable.

- counts:

  The variable in data containing counts, or `NULL` if each row
  represents a single observation.

- p.adjust.method:

  Adjustment method for *p*-values for multiple comparisons. Possible
  methods are: `"holm"` (default), `"hochberg"`, `"hommel"`,
  `"bonferroni"`, `"BH"`, `"BY"`, `"fdr"`, `"none"`.

- digits:

  Number of digits for rounding or significant figures. May also be
  `"signif"` to return significant figures or `"scientific"` to return
  scientific notation. Control the number of digits by adding the value
  as suffix, e.g. `digits = "scientific4"` to have scientific notation
  with 4 decimal places, or `digits = "signif5"` for 5 significant
  figures (see also [`signif()`](https://rdrr.io/r/base/Round.html)).

- conf.level:

  Scalar between `0` and `1` (default: `95%` confidence/credible
  intervals, `0.95`).

- alternative:

  Controls the type of confidence interval. By default, the effect-size
  function chooses the interval direction. Use `"two.sided"` for a
  two-sided interval, or `"greater"` or `"less"` for a one-sided
  interval. Partial matching is allowed (e.g., `"g"`, `"l"`, `"two"`).
  See section *One-Sided CIs* in the [effectsize_CIs
  vignette](https://easystats.github.io/effectsize/).

- ...:

  Currently ignored.

## Value

The returned object is a tibble data frame with the additional class
`"statsExpressions"`. The exact set of columns depends on the test and,
for functions that accept a `type` argument, on the chosen analysis
(parametric, non-parametric, robust, or Bayesian). Any given call
therefore returns *some* (not all) of the columns below.

**Hypothesis testing**

- `statistic`: the numeric value of a statistic

- `df` and/or `df.error`: degrees of freedom for the test. A *t*-test
  uses `df.error`, a chi-squared test uses `df`, and a parametric ANOVA
  uses both (numerator `df` and denominator `df.error`)

- `p.value`: the *p*-value associated with the observed statistic
  (two-sided unless a one-sided `alternative` is requested, where
  supported)

- `method`: the name of the inferential statistical test

**Effect size estimation**

- `effectsize`: the name of the effect size

- `estimate`: estimated value of the effect size

- `conf.level`: the coverage level of the confidence/credible interval
  (e.g. `0.95`); the interval itself spans `conf.low` to `conf.high`

- `conf.low`: lower bound for the effect size estimate

- `conf.high`: upper bound for the effect size estimate

- `conf.method`: method used to compute the confidence/credible interval

- `conf.distribution`: statistical distribution for the effect

**Bayesian analysis** (only when `type = "bayes"`)

- `bf10`: Bayes factor for the alternative hypothesis relative to the
  null

- `log_e_bf10`: natural logarithm of the Bayes factor (present for most,
  but not all, Bayesian analyses)

- `prior.distribution`, `prior.scale`, `prior.location`: prior
  specification used to compute the Bayes factor and posterior estimates

**Pairwise comparisons** (for
[`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
and `pairwise_contingency_table()`)

- `group1`, `group2`: the two levels being compared

- `p.adjust.method`: the adjustment method used for multiple comparisons

- `p.value.adj`: the adjusted *p*-value; returned by
  `pairwise_contingency_table()`. Note that
  [`pairwise_comparisons()`](https://www.indrapatil.com/statsExpressions/reference/pairwise_comparisons.md)
  instead folds the adjusted value into `p.value` (and does not return a
  separate `p.value.adj` column)

**Common columns**

- `n.obs`: sample size used for the analysis: observations for unpaired
  tests, complete subjects/pairs for paired two-sample tests and ANOVAs,
  or studies for meta-analysis

- `expression`: a list-column of pre-formatted
  [plotmath](https://rdrr.io/r/grDevices/plotmath.html) expressions;
  each element is a `language` object (not a character string)
  containing the statistical details, ready to be used in `{ggplot2}`
  (e.g. in [`labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
  or
  [`annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html))

For a per-function, column-by-column breakdown of the output (and an
explanation of the internal
[`add_expression_col()`](https://www.indrapatil.com/statsExpressions/reference/add_expression_col.md)
engine that builds the `expression` column), see the [Return value
schema](https://www.indrapatil.com/statsExpressions/articles/web_only/return_value_schema.html)
article. For more examples, see the [Data frame
outputs](https://www.indrapatil.com/statsExpressions/articles/web_only/dataframe_outputs.html)
article.

## Pairwise contingency table tests

Below is a summary of:

- the statistical test carried out for inferential statistics

- the type of effect size estimate and a measure of uncertainty for this
  estimate

- the functions used internally to compute these details

**Hypothesis testing**

|  |  |  |
|----|----|----|
| Test | *p*-value adjustment? | Function used |
| Pearson's chi-squared test | Yes | `stats::chisq.test(correct = FALSE)` |

**Effect size estimation**

|  |  |  |
|----|----|----|
| Effect size | CI available? | Function used |
| Cramer's *V* | Yes | [`effectsize::cramers_v()`](https://easystats.github.io/effectsize/reference/phi.html) |

**Why not Fisher's exact test?**

Each pairwise comparison is a 2 × *k* table, where *k* is the number of
levels of `y`. For such tables,
[`stats::fisher.test()`](https://rdrr.io/r/stats/fisher.test.html) uses
a network algorithm whose memory needs grow quickly with the number of
columns and the sample size. It can fail with a "FEXACT error" for
tables of quite ordinary size (for example, some 2 × 8 tables with about
30 observations per cell), and increasing its `workspace` does not
reliably help. Its alternative, a simulated *p*-value, makes the results
depend on the random seed and limits how small a *p*-value can be, which
matters after adjusting for multiple comparisons.

Pearson's chi-squared test has neither problem: it works for tables of
any size and is deterministic. It is also the test used by
[`contingency_table()`](https://www.indrapatil.com/statsExpressions/reference/contingency_table.md)
for the omnibus test of independence, and Cramer's *V* is derived from
its statistic, so the post hoc tests, the omnibus test, and the effect
sizes are consistent.

The chi-squared test relies on a large-sample approximation. When some
expected cell counts are small (below 5),
[`stats::chisq.test()`](https://rdrr.io/r/stats/chisq.test.html) warns
that the approximation may be incorrect, and its *p*-values should be
interpreted with caution.

## Citation

Patil, I., (2021). statsExpressions: R Package for Tidy Dataframes and
Expressions with Statistical Details. Journal of Open Source Software,
6(61), 3236, https://doi.org/10.21105/joss.03236

## Examples

``` r
# pairwise chi-squared tests with Holm adjustment
pairwise_contingency_table(
  data = as.data.frame(HairEyeColor),
  x = Hair,
  y = Eye,
  counts = Freq,
  p.adjust.method = "holm"
)
#> # A tibble: 6 × 14
#>   group1 group2  p.value p.value.adj estimate conf.level conf.low conf.high
#>   <chr>  <chr>     <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
#> 1 Black  Blond  2.68e-22    1.61e-21   0.655        0.95    0.518     0.779
#> 2 Black  Brown  1.90e- 3    3.80e- 3   0.174        0.95    0         0.269
#> 3 Black  Red    9.58e- 4    2.87e- 3   0.274        0.95    0         0.415
#> 4 Brown  Blond  1.93e-18    9.66e-18   0.448        0.95    0.343     0.541
#> 5 Brown  Red    1.51e- 1    1.51e- 1   0.0801       0.95    0         0.187
#> 6 Red    Blond  1.36e-11    5.45e-11   0.507        0.95    0.349     0.641
#>   effectsize        conf.method conf.distribution p.adjust.method
#>   <chr>             <chr>       <chr>             <chr>          
#> 1 Cramer's V (adj.) ncp         chisq             Holm           
#> 2 Cramer's V (adj.) ncp         chisq             Holm           
#> 3 Cramer's V (adj.) ncp         chisq             Holm           
#> 4 Cramer's V (adj.) ncp         chisq             Holm           
#> 5 Cramer's V (adj.) ncp         chisq             Holm           
#> 6 Cramer's V (adj.) ncp         chisq             Holm           
#>   test                       expression
#>   <chr>                      <list>    
#> 1 Pearson's chi-squared test <language>
#> 2 Pearson's chi-squared test <language>
#> 3 Pearson's chi-squared test <language>
#> 4 Pearson's chi-squared test <language>
#> 5 Pearson's chi-squared test <language>
#> 6 Pearson's chi-squared test <language>

# with counts data and Bonferroni adjustment
pairwise_contingency_table(
  data = as.data.frame(Titanic),
  x = Class,
  y = Survived,
  counts = Freq,
  p.adjust.method = "bonferroni"
)
#> # A tibble: 6 × 14
#>   group1 group2  p.value p.value.adj estimate conf.level conf.low conf.high
#>   <chr>  <chr>     <dbl>       <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
#> 1 1st    2nd    2.03e- 7    1.22e- 6    0.207       0.95   0.125     0.287 
#> 2 1st    3rd    1.14e-30    6.85e-30    0.357       0.95   0.296     0.419 
#> 3 1st    Crew   6.88e-36    4.13e-35    0.359       0.95   0.302     0.415 
#> 4 2nd    3rd    4.64e- 7    2.78e- 6    0.157       0.95   0.0926    0.220 
#> 5 2nd    Crew   1.25e- 8    7.48e- 8    0.164       0.95   0.105     0.222 
#> 6 3rd    Crew   5.62e- 1    1   e+ 0    0           0.95   0         0.0581
#>   effectsize        conf.method conf.distribution p.adjust.method
#>   <chr>             <chr>       <chr>             <chr>          
#> 1 Cramer's V (adj.) ncp         chisq             Bonferroni     
#> 2 Cramer's V (adj.) ncp         chisq             Bonferroni     
#> 3 Cramer's V (adj.) ncp         chisq             Bonferroni     
#> 4 Cramer's V (adj.) ncp         chisq             Bonferroni     
#> 5 Cramer's V (adj.) ncp         chisq             Bonferroni     
#> 6 Cramer's V (adj.) ncp         chisq             Bonferroni     
#>   test                       expression
#>   <chr>                      <list>    
#> 1 Pearson's chi-squared test <language>
#> 2 Pearson's chi-squared test <language>
#> 3 Pearson's chi-squared test <language>
#> 4 Pearson's chi-squared test <language>
#> 5 Pearson's chi-squared test <language>
#> 6 Pearson's chi-squared test <language>
```
