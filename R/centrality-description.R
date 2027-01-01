#' @title Data frame and expression for distribution properties
#'
#' @details
#'
#' This function describes a distribution for `y` variable for each level of the
#' grouping variable in `x` by a set of indices (e.g., measures of centrality,
#' dispersion, range, skewness, kurtosis, etc.). It additionally returns an
#' expression containing a specified centrality measure. The function internally
#' relies on [`datawizard::describe_distribution()`] function.
#'
#' @description
#' Parametric, non-parametric, robust, and Bayesian measures of centrality.
#'
#' @section Centrality measures:
#'
#' ```{r child="man/rmd-fragments/centrality_description.Rmd"}
#' ```
#'
#' @returns
#'
#' ```{r child="man/rmd-fragments/return_centrality.Rmd"}
#' ```
#'
#' @param x The grouping (or independent) variable in `data`.
#' @inheritParams oneway_anova
#' @param ... Currently ignored.
#'
#' @autoglobal
#'
#' @example man/examples/examples-centrality-description.R
#'
#' @template citation
#'
#' @export
centrality_description <- function(
  data,
  x,
  y,
  type = "parametric",
  conf.level = 0.95,
  tr = 0.2,
  digits = 2L,
  ...
) {
  centrality <- recode_values(
    extract_stats_type(type),
    "parametric" ~ "mean",
    "nonparametric" ~ "median",
    "robust" ~ "trimmed",
    "bayes" ~ "MAP"
  )

  x <- ensym(x)
  y <- ensym(y)
  x_name <- as_name(x)
  y_name <- as_name(y)

  # temporary names, so that `x` and `y` can't clash with the summary columns
  select(data, .group = {{ x }}, .response = {{ y }}) |>
    tidyr::drop_na() |>
    datawizard::describe_distribution(
      select = ".response",
      by = ".group",
      centrality = centrality,
      threshold = tr,
      verbose = FALSE,
      ci = conf.level
    ) |>
    standardize_names(style = "broom") |>
    select(-all_of("variable")) |>
    rename(!!x_name := all_of(".group")) |>
    rename_with(\(name) gsub(".mean|.median|.trimmed|.map", "", name)) |>
    mutate(
      expression = glue(
        "list(widehat(mu)[{.env$centrality}]=='{format_value(estimate, .env$digits)}')"
      ),
      n.expression = paste0({{ x }}, "\n(n = ", .prettyNum(n.obs), ")")
    ) |>
    arrange({{ x }}) |>
    select({{ x }}, !!y_name := estimate, everything()) |>
    .glue_to_expression()
}
