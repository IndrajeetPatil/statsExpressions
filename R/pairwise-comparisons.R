#' @title Multiple pairwise comparison for one-way design
#'
#' @description
#'
#' Calculate parametric, non-parametric, robust, and Bayes Factor pairwise
#' comparisons between group levels with corrections for multiple testing.
#'
#' @inheritParams two_sample_test
#' @param p.adjust.method Adjustment method for *p*-values for multiple
#'   comparisons. Possible methods are: `"holm"` (default), `"hochberg"`,
#'   `"hommel"`, `"bonferroni"`, `"BH"`, `"BY"`, `"fdr"`, `"none"`.
#' @param ... Additional arguments passed to the underlying pairwise test
#'   function for the parametric and non-parametric tests (see the table
#'   below). Ignored for robust and Bayesian tests.
#'
#' @section Pairwise comparison tests:
#'
#' ```{r child="man/rmd-fragments/table_intro.Rmd"}
#' ```
#'
#' ```{r child="man/rmd-fragments/pairwise_comparisons.Rmd"}
#' ```
#'
#' @returns
#'
#' ```{r child="man/rmd-fragments/return.Rmd"}
#' ```
#'
#' @references For more, see:
#' <https://www.indrapatil.com/ggstatsplot/articles/web_only/pairwise.html>
#'
#' @autoglobal
#'
#' @examples
#' \dontshow{if (identical(Sys.getenv("NOT_CRAN"), "true")) withAutoprint(\{ # examplesIf}
#' @example man/examples/examples-pairwise-comparisons.R
#' @examples
#' \dontshow{\}) # examplesIf}
#'
#' @template citation
#'
#' @export
pairwise_comparisons <- function(
  data,
  x,
  y,
  subject.id = NULL,
  type = "parametric",
  paired = FALSE,
  var.equal = FALSE,
  tr = 0.2,
  bf.prior = 0.707,
  p.adjust.method = "holm",
  digits = 2L,
  exact = FALSE,
  ...
) {
  # data -------------------------------------------

  type <- extract_stats_type(type)
  x <- ensym(x)
  y <- ensym(y)

  data <- long_to_wide_converter(
    data,
    x = {{ x }},
    y = {{ y }},
    subject.id = {{ subject.id }},
    paired = paired,
    spread = FALSE
  )

  # Bayesian --------------------------------

  if (type == "bayes") {
    df_pair <- .map_group_pairs(data, {{ x }}, function(data_pair) {
      two_sample_test(
        data = data_pair,
        x = {{ x }},
        y = {{ y }},
        paired = paired,
        bf.prior = bf.prior,
        type = "bayes"
      )
    }) |>
      mutate(
        expression = glue(
          "list(log[e]*(BF['01'])=='{format_value(-log(bf10), .env$digits)}')"
        ),
        test = "Student's t"
      ) |>
      arrange(group1, group2) |>
      select(-method) |>
      .glue_to_expression()

    return(df_pair)
  }

  # frequentist ------------------------------

  # a few functions expect these as vectors
  x_vec <- pull(data, {{ x }})
  y_vec <- pull(data, {{ y }})
  g_vec <- pull(data, .rowid)
  .f.args <- list(paired = paired, p.adjust.method = "none", exact = exact, ...)

  if (type == "robust") {
    df_pair <- if (paired) {
      WRS2::rmmcp(y = y_vec, groups = x_vec, blocks = g_vec, tr = tr)
    } else {
      WRS2::lincon(new_formula(y, x), data, tr = tr, method = "none")
    }

    df_pair <- tidy_model_parameters(df_pair)
    test <- "Yuen's trimmed means"
  } else {
    if (type == "nonparametric") {
      if (paired) {
        .f <- PMCMRplus::durbinAllPairsTest
        test <- "Durbin-Conover"
      } else {
        .f <- PMCMRplus::kwAllPairsDunnTest
        test <- "Dunn"
      }

      # Durbin-Conover needs `y`, but it can't be a common argument because
      # `pairwise.t.test()` would pass it on to `t.test()`
      .f.args$y <- y_vec
    } else if (var.equal || paired) {
      .f <- stats::pairwise.t.test
      test <- "Student's t"
    } else {
      .f <- PMCMRplus::gamesHowellTest
      test <- "Games-Howell"
    }

    df_pair <- suppressWarnings(exec(
      .f,
      # Dunn, Games-Howell, Student's t-test
      x = y_vec,
      g = x_vec,
      # Durbin-Conover test
      groups = x_vec,
      blocks = g_vec,
      # common
      !!!.f.args
    )) |>
      tidy_model_parameters() |>
      select(-matches("^parameter[12]$")) |>
      rename(group2 = group1, group1 = group2)
  }

  # expression formatting ----------------------------------

  df_pair |>
    mutate(across(where(is.factor), as.character)) |>
    arrange(group1, group2) |>
    select(group1, group2, everything()) |>
    .pairwise_p_adjust_expr(p.adjust.method, digits, test) |>
    mutate(p.value = p.value.adj, p.value.adj = NULL) |>
    select(-matches("p.adjustment|^method$")) |>
    .glue_to_expression()
}

#' Apply `.f` to the data for each pair of levels of the factor `x`, and prepend
#' the two levels to its one-row data frame
#' @autoglobal
#' @noRd
.map_group_pairs <- function(data, x, .f) {
  # reversing twice orders pairs by their later level, as the frequentist tests
  # do; seeded Bayesian results depend on the order in which pairs are sampled
  levels(pull(data, {{ x }})) |>
    rev() |>
    utils::combn(2L, simplify = FALSE) |>
    rev() |>
    map_vec(function(pair) {
      bind_cols(
        tibble(group1 = pair[[2L]], group2 = pair[[1L]]),
        .f(droplevels(filter(data, {{ x }} %in% .env$pair)))
      )
    })
}

#' @noRd
.pairwise_p_adjust_expr <- function(data, p.adjust.method, digits, test) {
  method_label <- insight::format_capitalize(p.adjust.method) |>
    replace_values(c("BH", "Fdr") ~ "FDR")

  p_subscript <- if (method_label == "None") {
    "unadj."
  } else {
    glue("'{method_label}'-adj.")
  }

  mutate(
    data,
    p.value.adj = stats::p.adjust(p = p.value, method = p.adjust.method),
    p.adjust.method = method_label,
    test = .env$test,
    expression = glue(
      "list(italic(p)[{.env$p_subscript}]=='{format_value(p.value.adj, .env$digits)}')"
    )
  )
}
