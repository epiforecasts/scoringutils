# nolint start: object_usage_linter
make_mv_point <- function() {
  data <- na.omit(data.table::copy(example_point))
  as_forecast_multivariate_point(
    data,
    forecast_unit = c(
      "location", "model", "target_type",
      "target_end_date", "horizon"
    ),
    joint_across = "location"
  )
}
# nolint end

test_that(
  "as_forecast_multivariate_point() creates expected structure",
  {
    result <- make_mv_point()

    expect_snapshot({
      cat("Class:", class(result), "\n")
      cat(
        "Forecast type:",
        get_forecast_type(result), "\n"
      )
      cat(
        "Forecast unit:",
        toString(get_forecast_unit(result)), "\n"
      )
      cat("Number of rows:", nrow(result), "\n")
      cat("Number of columns:", ncol(result), "\n")
      cat(
        "Column names:",
        toString(names(result)), "\n"
      )
      cat(
        "Number of unique groups:",
        length(unique(result$.mv_group_id)), "\n"
      )
    })
  }
)

test_that(
  "is_forecast_multivariate_point() works as expected",
  {
    mv_point <- make_mv_point()
    expect_true(is_forecast_multivariate_point(mv_point))
    expect_false(
      is_forecast_multivariate_point(example_binary)
    )
    expect_false(
      is_forecast_multivariate_point(example_point)
    )
    expect_false(is_forecast_point(mv_point))
  }
)

test_that(
  "get_metrics.forecast_multivariate_point() works as expected",
  {
    mv_point <- make_mv_point()
    result <- get_metrics(mv_point)
    expect_type(result, "list")
    expect_named(result, "variogram_score")
  }
)

test_that(
  "score.forecast_multivariate_point() works as expected",
  {
    mv_point <- make_mv_point()

    scores <- score(mv_point)
    expect_true(is.data.table(scores))
    expect_true("variogram_score" %in% names(scores))
    expect_type(scores$variogram_score, "double")
  }
)

test_that(
  "variogram_score_multivariate_point() matches scoringRules::vs_sample()",
  {
    set.seed(42)
    d <- 4
    obs1 <- rnorm(d)
    pred1 <- rnorm(d)
    obs2 <- rnorm(d)
    pred2 <- rnorm(d)

    vs_sr1 <- scoringRules::vs_sample(
      y = obs1, dat = matrix(pred1, ncol = 1)
    )
    vs_sr2 <- scoringRules::vs_sample(
      y = obs2, dat = matrix(pred2, ncol = 1)
    )

    vs_su <- variogram_score_multivariate_point(
      observed = c(obs1, obs2),
      predicted = matrix(c(pred1, pred2), ncol = 1),
      mv_group_id = c(rep(1, d), rep(2, d))
    )
    expect_equal(
      unname(vs_su), c(vs_sr1, vs_sr2),
      tolerance = 1e-6
    )
  }
)

test_that(
  "variogram_score_multivariate_point() passes w_vs to scoringRules::vs_sample()",
  {
    set.seed(42)
    d <- 4
    obs1 <- rnorm(d)
    pred1 <- rnorm(d)
    obs2 <- rnorm(d)
    pred2 <- rnorm(d)
    observed <- c(obs1, obs2)
    predicted <- matrix(c(pred1, pred2), ncol = 1)
    mv_group_id <- c(rep(1, d), rep(2, d))
    w_vs <- outer(1:d, 1:d, function(i, j) 1 / (1 + abs(i - j)))

    vs_sr <- c(
      scoringRules::vs_sample(
        y = obs1, dat = matrix(pred1, ncol = 1), w_vs = w_vs
      ),
      scoringRules::vs_sample(
        y = obs2, dat = matrix(pred2, ncol = 1), w_vs = w_vs
      )
    )
    vs_su <- variogram_score_multivariate_point(
      observed, predicted, mv_group_id, w_vs = w_vs
    )
    expect_equal(unname(vs_su), vs_sr, tolerance = 1e-6)

    vs_unweighted <- variogram_score_multivariate_point(
      observed, predicted, mv_group_id
    )
    expect_false(isTRUE(all.equal(vs_su, vs_unweighted)))
  }
)

test_that(
  "score.forecast_multivariate_point() creates expected output",
  {
    mv_point <- make_mv_point()

    scores <- score(mv_point)

    expect_snapshot({
      cat("Class:", class(scores), "\n")
      cat("Number of rows:", nrow(scores), "\n")
      cat("Number of columns:", ncol(scores), "\n")
      cat(
        "Column names:",
        toString(names(scores)), "\n"
      )
      cat(
        "Variogram score range:",
        paste(
          range(scores$variogram_score, na.rm = TRUE),
          collapse = " to "
        ), "\n"
      )
      cat(
        "Number of non-NA scores:",
        sum(!is.na(scores$variogram_score)), "\n"
      )
    })
  }
)

test_that(
  "as_forecast_multivariate_point() handles errors appropriately",
  {
    data <- na.omit(data.table::as.data.table(example_point))

    expect_error(
      as_forecast_multivariate_point(data),
      "joint_across.*must be provided"
    )

    expect_error(
      as_forecast_multivariate_point(
        data,
        joint_across = c("nonexistent_column")
      ),
      "Must be a subset of"
    )

    bad_data <- data.table::copy(data)
    bad_data[, predicted := as.character(predicted)]
    expect_error(
      as_forecast_multivariate_point(
        bad_data,
        forecast_unit = c(
          "location", "model", "target_type",
          "target_end_date", "horizon"
        ),
        joint_across = "location"
      ),
      "Checking `forecast`: Assertion on 'predicted' failed"
    )
  }
)

test_that("score() drops multivariate point groups with missing values", {
  data <- data.table::CJ(model = c("m1", "m2"), location = c("A", "B", "C"))
  data[, predicted := c(1, 2, 4, 2, 3, 5)]
  data[, observed := c(1.5, 2.5, 3, 1.5, 2.5, 3)]
  scores_m2 <- score(
    as_forecast_multivariate_point(data[model == "m2"], joint_across = "location")
  )

  incomplete <- data.table::copy(data)
  incomplete[model == "m1" & location == "C", predicted := NA]
  forecast <- suppressMessages(
    as_forecast_multivariate_point(incomplete, joint_across = "location")
  )
  expect_warning(
    scores <- score(forecast),
    "Removed 1 multivariate forecast that was partly missing"
  )
  expect_identical(scores$model, "m2")
  expect_equal(scores$variogram_score, scores_m2$variogram_score) # nolint: expect_identical_linter
})
