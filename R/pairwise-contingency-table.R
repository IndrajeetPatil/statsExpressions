#' @title Pairwise contingency table analyses
#'
#' @description
#'
#' Pairwise Fisher's exact tests as post hoc tests for contingency table
#' analyses, with effect sizes (Cramer's *V*) and *p*-value adjustment for
#' multiple comparisons.
#'
#' @inheritParams contingency_table
#' @inheritParams pairwise_comparisons
#' @param ... Additional arguments passed to [`stats::fisher.test()`]. If a
#'   table is too large for the exact test, its *p*-value is computed by Monte
#'   Carlo simulation instead (`simulate.p.value = TRUE`), and the `test`
#'   column says so; set a seed for reproducible results.
#'
#' @section Pairwise contingency table tests:
#'
#' ```{r child="man/rmd-fragments/table_intro.Rmd"}
#' ```
#'
#' ```{r child="man/rmd-fragments/pairwise_contingency_table.Rmd"}
#' ```
#'
#' @returns
#'
#' ```{r child="man/rmd-fragments/return.Rmd"}
#' ```
#'
#' @autoglobal
#'
#' @examplesIf identical(Sys.getenv("NOT_CRAN"), "true") && rlang::is_installed("ggplot2")
#' # pairwise Fisher's exact tests with Holm adjustment
#' pairwise_contingency_table(
#'   data = mtcars,
#'   x = cyl,
#'   y = am,
#'   p.adjust.method = "holm"
#' )
#'
#' # with counts data and Bonferroni adjustment
#' pairwise_contingency_table(
#'   data = as.data.frame(Titanic),
#'   x = Class,
#'   y = Survived,
#'   counts = Freq,
#'   p.adjust.method = "bonferroni"
#' )
#'
#' # tables too large for the exact test get a simulated p-value
#' set.seed(123)
#' pairwise_contingency_table(data = ggplot2::mpg, x = drv, y = class)
#'
#' @template citation
#'
#' @export
pairwise_contingency_table <- function(
  data,
  x,
  y,
  counts = NULL,
  p.adjust.method = "holm",
  digits = 2L,
  conf.level = 0.95,
  alternative = "two.sided",
  ...
) {
  # data -------------------------------------------

  x <- ensym(x)
  y <- ensym(y)

  data <- .untable_by_counts(data, {{ x }}, {{ y }}, {{ counts }}) |>
    mutate({{ x }} := droplevels(as.factor({{ x }})))

  # pairwise comparisons -------------------------------------------

  x_levels <- levels(pull(data, {{ x }}))
  pair_list <- utils::combn(x_levels, 2L, simplify = FALSE)

  df_pair <- map_vec(pair_list, function(pair) {
    xtab <- table(droplevels(filter(data, {{ x }} %in% .env$pair)))

    fisher_result <- .fisher_test(xtab, alternative = alternative, ...)
    es_result <- effectsize::cramers_v(
      xtab,
      ci = conf.level,
      alternative = alternative
    )

    bind_cols(
      tibble(
        group1 = pair[[1L]],
        group2 = pair[[2L]],
        p.value = fisher_result$p.value,
        test = fisher_result$test
      ),
      tidy_model_effectsize(es_result)
    )
  })

  # p-value adjustment and expression -------------------------------------------

  df_pair <- arrange(df_pair, group1, group2)

  if (any(df_pair$test != "Fisher's exact test")) {
    rlang::inform(c(
      "Table too large for an exact Fisher's test; p-value simulated instead.",
      i = "Set a seed with `set.seed()` for reproducible results."
    ))
  }

  df_pair |>
    select(-test) |>
    .pairwise_p_adjust_expr(p.adjust.method, digits, df_pair$test) |>
    relocate(p.value.adj, .after = p.value) |>
    .glue_to_expression()
}


# Fisher's exact test, falling back to a Monte Carlo p-value when the table is
# too large for the exact network algorithm's workspace
#' @noRd
.fisher_test <- function(xtab, ...) {
  tryCatch(
    list(
      p.value = stats::fisher.test(xtab, ...)$p.value,
      test = "Fisher's exact test"
    ),
    error = function(e) {
      # nocov start
      # only workspace errors from the exact algorithm are expected here
      if (!grepl("FEXACT error", conditionMessage(e), fixed = TRUE)) {
        stop(e)
      }
      # nocov end
      # replace any `simulate.p.value` the caller passed via `...`
      fisher_args <- utils::modifyList(list(...), list(simulate.p.value = TRUE))
      list(
        p.value = exec(stats::fisher.test, xtab, !!!fisher_args)$p.value,
        test = "Fisher's exact test (simulated p-value)"
      )
    }
  )
}
