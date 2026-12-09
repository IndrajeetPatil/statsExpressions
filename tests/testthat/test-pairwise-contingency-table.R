# `msleep` has `NA`s; `Titanic` is counts data
patrick::with_parameters_test_that(
  "pairwise_contingency_table() works:",
  {
    # `exec()` inlines the column names, as if they were typed in the call
    # small expected counts trigger the chi-squared approximation warning
    df <- suppressWarnings(rlang::exec(
      pairwise_contingency_table,
      data = data,
      x = x,
      y = y,
      counts = counts,
      p.adjust.method = p.adjust.method,
      digits = digits,
      conf.level = conf.level,
      alternative = alternative
    ))

    expect_snapshot(select(df, -expression))
    expect_snapshot(df[["expression"]])
  },
  .cases = dplyr::tibble(
    .test_name = c(
      "basic",
      "with counts",
      "no adjustment",
      "data with NAs",
      "custom conf.level and alternative",
      "custom digits"
    ),
    data = list(mtcars, as.data.frame(Titanic), mtcars, msleep, mtcars, mtcars),
    x = c("cyl", "Class", "cyl", "vore", "cyl", "cyl"),
    y = c("am", "Survived", "am", "conservation", "am", "am"),
    counts = list(NULL, "Freq", NULL, NULL, NULL, NULL),
    p.adjust.method = c("bonferroni", "fdr", "none", "holm", "holm", "BH"),
    digits = c(2L, 2L, 2L, 2L, 2L, 4L),
    conf.level = c(0.95, 0.95, 0.95, 0.95, 0.90, 0.95),
    alternative = c(rep("two.sided", 4L), "greater", "two.sided")
  )
)

test_that("pairwise_contingency_table() adjusts p-values only when asked", {
  hair_eye <- as.data.frame(HairEyeColor)
  df <- pairwise_contingency_table(
    hair_eye,
    Hair,
    Eye,
    counts = Freq,
    p.adjust.method = "bonferroni"
  )
  df_none <- pairwise_contingency_table(
    hair_eye,
    Hair,
    Eye,
    counts = Freq,
    p.adjust.method = "none"
  )

  expect_true(all(df$p.value.adj >= df$p.value))
  expect_identical(df_none$p.value, df_none$p.value.adj)
})

test_that("pairwise_contingency_table works with `pair` as grouping name", {
  hair_eye <- as.data.frame(HairEyeColor)
  expected <- pairwise_contingency_table(hair_eye, Hair, Eye, counts = Freq)
  df <- pairwise_contingency_table(
    rename(hair_eye, pair = Hair),
    pair,
    Eye,
    counts = Freq
  )

  expect_identical(df[["expression"]], expected[["expression"]])
})

test_that("pairwise_contingency_table() works for tables too large for Fisher's test", {
  # `stats::fisher.test()` runs out of workspace for every 2 x 8 sub-table
  df <- expand.grid(x = c("a", "b", "c"), y = letters[1:8])
  df$n <- c(
    26L,
    37L,
    36L,
    32L,
    21L,
    32L,
    34L,
    33L,
    28L,
    38L,
    32L,
    26L,
    28L,
    27L,
    29L,
    35L,
    34L,
    33L,
    35L,
    34L,
    30L,
    19L,
    32L,
    35L
  )

  res <- pairwise_contingency_table(df, x, y, counts = n)

  expect_snapshot(select(res, -expression))
  expect_snapshot(res[["expression"]])
})

test_that("pairwise_contingency_table() warns when expected counts are small", {
  # one warning per affected pair, so collect them all
  msgs <- capture_warnings(pairwise_contingency_table(mtcars, cyl, am))

  expect_match(msgs, "Chi-squared approximation may be incorrect", all = FALSE)
})
