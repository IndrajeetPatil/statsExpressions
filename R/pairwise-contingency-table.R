#' @title Pairwise contingency table analyses
#'
#' @description
#'
#' Pairwise Pearson's chi-squared tests as post hoc tests for contingency table
#' analyses, with effect sizes (Cramer's *V*) and *p*-value adjustment for
#' multiple comparisons.
#'
#' @inheritParams contingency_table
#' @inheritParams pairwise_comparisons
#' @param ... Currently ignored.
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
#' @examplesIf identical(Sys.getenv("NOT_CRAN"), "true")
#' # pairwise chi-squared tests with Holm adjustment
#' pairwise_contingency_table(
#'   data = as.data.frame(HairEyeColor),
#'   x = Hair,
#'   y = Eye,
#'   counts = Freq,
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

    # no continuity correction, as in the omnibus test in `contingency_table()`
    chisq_result <- stats::chisq.test(xtab, correct = FALSE)
    es_result <- effectsize::cramers_v(
      xtab,
      ci = conf.level,
      alternative = alternative
    )

    bind_cols(
      tibble(
        group1 = pair[[1L]],
        group2 = pair[[2L]],
        p.value = chisq_result$p.value
      ),
      tidy_model_effectsize(es_result)
    )
  })

  # p-value adjustment and expression -------------------------------------------

  df_pair |>
    arrange(group1, group2) |>
    .pairwise_p_adjust_expr(
      p.adjust.method,
      digits,
      "Pearson's chi-squared test"
    ) |>
    relocate(p.value.adj, .after = p.value) |>
    .glue_to_expression()
}
