patrick::with_parameters_test_that(
  "t_robust works:",
  {
    set.seed(123)
    # `exec()` inlines the column names, as if they were typed in the call
    df <- rlang::exec(
      two_sample_test,
      type = "r",
      data = data,
      x = x,
      y = y,
      paired = paired,
      conf.level = conf.level,
      digits = digits
    )

    expect_snapshot(select(df, -expression))
    expect_snapshot(df[["expression"]])
  },
  .cases = dplyr::tibble(
    .test_name = c(
      "within-subjects without NAs",
      "within-subjects with NAs",
      "between-subjects without NAs",
      "between-subjects with NAs"
    ),
    data = list(
      iris_long_two_groups,
      bugs_long_two_groups,
      mtcars,
      msleep_two_groups
    ),
    x = c("condition", "condition", "am", "vore"),
    y = c("value", "desire", "wt", "brainwt"),
    paired = c(TRUE, TRUE, FALSE, FALSE),
    conf.level = c(0.95, 0.95, 0.99, 0.90),
    digits = c(4L, 3L, 3L, 4L)
  )
)

test_that("Yuen's t statistic has the sign of the trimmed-mean difference", {
  set.seed(1)
  df <- data.frame(
    y = c(rnorm(20), rnorm(20) + 1),
    x = factor(rep(c("a", "b"), each = 20L))
  )
  res <- two_sample_test(df, x, y, type = "robust")
  res_rev <- two_sample_test(
    transform(df, x = factor(x, levels = c("b", "a"))),
    x,
    y,
    type = "robust"
  )

  expect_lt(res$statistic, 0)
  expect_gt(res_rev$statistic, 0)
  expect_equal(res$statistic, -res_rev$statistic)
  expect_equal(res$p.value, res_rev$p.value)
})
