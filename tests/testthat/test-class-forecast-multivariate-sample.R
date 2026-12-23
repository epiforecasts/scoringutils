# ==============================================================================
# as_forecast_multivariate_sample() # nolint: commented_code_linter
# ==============================================================================
test_that("as_forecast_multivariate_sample() works as expected", {
  test <- na.omit(data.table::copy(example_sample_continuous))
  data.table::setnames(test,
    old = c("observed", "predicted", "sample_id"),
    new = c("obs", "pred", "sample")
  )
  expect_no_condition(
    as_forecast_multivariate_sample(test,
      observed = "obs", predicted = "pred",
      forecast_unit = c(
        "location", "model", "target_type",
        "target_end_date", "horizon"
      ),
      joint_across = "location",
      sample_id = "sample"
    )
  )
})

test_that("as_forecast_multivariate_sample() errors on non-numeric observed and predicted", {
  df <- data.frame(
    observed = as.character(c(5, 5, 5, 6, 6, 6)),
    predicted = as.character(c(4, 5, 6, 5, 6, 7)),
    sample_id = rep(1:3, 2),
    location = rep(c("A", "B"), each = 3),
    model = "m1"
  )
  expect_error(
    as_forecast_multivariate_sample(df, joint_across = "location"),
    "Must be of type 'numeric', not 'character'"
  )

  df$observed <- c(5, 5, 5, 6, 6, 6)
  expect_error(
    as_forecast_multivariate_sample(df, joint_across = "location"),
    "Must be of type 'numeric', not 'character'"
  )
})

test_that("as_forecast_multivariate_sample() creates expected structure", {
  test <- na.omit(data.table::copy(example_sample_continuous))
  data.table::setnames(test,
    old = c("observed", "predicted", "sample_id"),
    new = c("obs", "pred", "sample")
  )

  result <- as_forecast_multivariate_sample(test,
    observed = "obs", predicted = "pred",
    forecast_unit = c(
      "location", "model", "target_type",
      "target_end_date", "horizon"
    ),
    joint_across = "location",
    sample_id = "sample"
  )

  # Snapshot the print output to capture the structure
  expect_snapshot(print(result))

  # Snapshot the class and structure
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
})

test_that("class has expected structure", {
  result <- as_forecast_multivariate_sample(
    na.omit(data.table::copy(example_sample_continuous)),
    joint_across = "location"
  )
  expect_s3_class(result, "forecast_multivariate_sample")
  expect_s3_class(result, "forecast")
  expect_false(inherits(result, "forecast_sample_multivariate"))
})


# ==============================================================================
# is_forecast_multivariate_sample()
# ==============================================================================
test_that("is_forecast_multivariate_sample() works as expected", {
  expect_true(
    is_forecast_multivariate_sample(example_multivariate_sample)
  )
  expect_false(
    is_forecast_multivariate_sample(example_binary)
  )
  expect_false(
    is_forecast_sample(example_multivariate_sample)
  )
})



# ==============================================================================
# get_metrics.forecast_multivariate_sample()
# ==============================================================================

test_that(
  "get_metrics.forecast_multivariate_sample() works as expected",
  {
    expect_type(
      get_metrics(example_multivariate_sample), "list"
    )
  }
)


# ==============================================================================
# set_grouping() and get_grouping()
# ==============================================================================
test_that("set_grouping() works as expected", {
  data <- example_multivariate_sample
  grouping <- c("model", "target_type", "target_end_date", "horizon")

  # Test basic functionality
  result <- set_grouping(data, grouping)
  expect_true(".mv_group_id" %in% names(result))
  expect_type(result$.mv_group_id, "integer")

  # Test that groups are consistent
  group_counts <- as.data.table(result)[, .N, by = .mv_group_id]
  expect_true(all(group_counts$N > 0))
})

test_that("get_grouping() works as expected", {
  data <- example_multivariate_sample
  grouping <- c(
    "model", "target_type", "target_end_date", "horizon"
  )
  joint_across <- setdiff(get_forecast_unit(data), grouping)
  data <- set_grouping(data, joint_across)

  # Test that get_grouping returns the correct columns
  result <- get_grouping(data)
  expect_type(result, "character")
  expect_true(all(grouping %in% result))
})

test_that(
  "get_grouping() errors when mv_group_id is missing",
  {
    data <- example_multivariate_sample

    # Remove the mv_group_id column
    data_bad <- as.data.table(data)
    data_bad[, .mv_group_id := NULL]

    expect_error(
      get_grouping(data_bad),
      "No column `.mv_group_id` found in the forecast object."
    )
  }
)

test_that("set_grouping() preserves existing keys correctly", {
  data <- example_multivariate_sample
  grouping <- c(
    "model", "target_type", "target_end_date", "horizon"
  )

  # Test case 1: No existing keys
  data_no_keys <- copy(data)
  nokeys <- NULL
  setkeyv(data_no_keys, nokeys)  # Ensure no keys
  expect_null(key(data_no_keys))

  result_no_keys <- set_grouping(data_no_keys, grouping)
  expect_null(key(result_no_keys))  # Should still have no keys

  # Test case 2: With existing keys
  data_with_keys <- copy(data)
  keys <- c("location", "model")
  setkeyv(data_with_keys, keys)  # Set some keys
  original_keys <- key(data_with_keys)
  expect_equal(original_keys, c("location", "model"))

  result_with_keys <- set_grouping(
    data_with_keys, grouping
  )
  expect_equal(key(result_with_keys), original_keys)

  # Test case 3: Verify functionality still works with keys preserved
  expect_true(".mv_group_id" %in% names(result_with_keys))
  expect_type(result_with_keys$.mv_group_id, "integer")

  # Test that groups are consistent
  group_counts <- as.data.table(
    result_with_keys
  )[, .N, by = .mv_group_id]
  expect_true(all(group_counts$N > 0))
})

# ==============================================================================
# variogram_score_multivariate()
# ==============================================================================
test_that(
  "variogram_score_multivariate() works as expected",
  {
    data <- example_multivariate_sample

    # Test that variogram score is included in default metrics
    metrics <- get_metrics(data)
    expect_true("variogram_score" %in% names(metrics))

    # Test basic scoring includes variogram_score
    scores <- score(data)
    expect_true(is.data.table(scores))
    expect_true("variogram_score" %in% names(scores))

    # Test that scores are numeric and non-negative
    expect_type(scores$variogram_score, "double")
    expect_true(
      all(scores$variogram_score >= 0, na.rm = TRUE)
    )
  }
)

test_that(
  "variogram_score_multivariate() matches scoringRules::vs_sample()",
  {
    set.seed(123)
    d <- 4
    m <- 20

    obs1 <- rnorm(d)
    fc1 <- replicate(m, rnorm(d))
    obs2 <- rnorm(d)
    fc2 <- replicate(m, rnorm(d))

    vs_sr1 <- scoringRules::vs_sample(y = obs1, dat = fc1)
    vs_sr2 <- scoringRules::vs_sample(y = obs2, dat = fc2)
    vs_sr <- c(vs_sr1, vs_sr2)

    vs_su <- variogram_score_multivariate(
      observed = c(obs1, obs2),
      predicted = rbind(fc1, fc2),
      mv_group_id = c(rep(1, d), rep(2, d))
    )
    expect_equal(
      unname(vs_su), vs_sr,
      tolerance = 1e-6
    )

    vs_sr_p1_1 <- scoringRules::vs_sample(
      y = obs1, dat = fc1, p = 1
    )
    vs_sr_p1_2 <- scoringRules::vs_sample(
      y = obs2, dat = fc2, p = 1
    )
    vs_su_p1 <- variogram_score_multivariate(
      observed = c(obs1, obs2),
      predicted = rbind(fc1, fc2),
      mv_group_id = c(rep(1, d), rep(2, d)),
      p = 1
    )
    expect_equal(
      unname(vs_su_p1), c(vs_sr_p1_1, vs_sr_p1_2),
      tolerance = 1e-6
    )

    # sample weights w and pairwise weights w_vs are passed through
    w <- runif(m)
    w <- w / sum(w)
    w_vs <- outer(1:d, 1:d, function(i, j) 1 / (1 + abs(i - j)))

    vs_su_w <- variogram_score_multivariate(
      observed = c(obs1, obs2),
      predicted = rbind(fc1, fc2),
      mv_group_id = c(rep(1, d), rep(2, d)),
      w = w
    )
    vs_sr_w <- c(
      scoringRules::vs_sample(y = obs1, dat = fc1, w = w),
      scoringRules::vs_sample(y = obs2, dat = fc2, w = w)
    )
    expect_equal(unname(vs_su_w), vs_sr_w, tolerance = 1e-6)
    expect_false(isTRUE(all.equal(vs_su_w, vs_su)))

    vs_su_wvs <- variogram_score_multivariate(
      observed = c(obs1, obs2),
      predicted = rbind(fc1, fc2),
      mv_group_id = c(rep(1, d), rep(2, d)),
      w_vs = w_vs
    )
    vs_sr_wvs <- c(
      scoringRules::vs_sample(y = obs1, dat = fc1, w_vs = w_vs),
      scoringRules::vs_sample(y = obs2, dat = fc2, w_vs = w_vs)
    )
    expect_equal(unname(vs_su_wvs), vs_sr_wvs, tolerance = 1e-6)
    expect_false(isTRUE(all.equal(vs_su_wvs, vs_su)))

    vs_su_both <- variogram_score_multivariate(
      observed = c(obs1, obs2),
      predicted = rbind(fc1, fc2),
      mv_group_id = c(rep(1, d), rep(2, d)),
      w = w, w_vs = w_vs
    )
    vs_sr_both <- c(
      scoringRules::vs_sample(y = obs1, dat = fc1, w = w, w_vs = w_vs),
      scoringRules::vs_sample(y = obs2, dat = fc2, w = w, w_vs = w_vs)
    )
    expect_equal(unname(vs_su_both), vs_sr_both, tolerance = 1e-6)
  }
)

test_that(
  "variogram_score_multivariate() works with custom p",
  {
    data <- example_multivariate_sample

    # Test with p = 1
    scores_p1 <- score(
      data,
      metrics = list(
        variogram_score = purrr::partial(
          variogram_score_multivariate, p = 1
        )
      )
    )
    expect_true(is.data.table(scores_p1))
    expect_type(scores_p1$variogram_score, "double")
    expect_true(
      all(scores_p1$variogram_score >= 0, na.rm = TRUE)
    )

    # Test with p = 0.5 (default)
    scores_p05 <- score(
      data,
      metrics = list(
        variogram_score = variogram_score_multivariate
      )
    )
    expect_type(scores_p05$variogram_score, "double")

    # Scores with different p values should differ
    expect_false(
      all(scores_p1$variogram_score ==
            scores_p05$variogram_score)
    )
  }
)


# ==============================================================================
# score.forecast_multivariate_sample()
# ==============================================================================
test_that(
  "score.forecast_multivariate_sample() works as expected",
  {
    data <- example_multivariate_sample

    # Test basic scoring
    scores <- score(data)
    expect_true(is.data.table(scores))
    expect_true("energy_score" %in% names(scores))
    expect_true("variogram_score" %in% names(scores))

    # Test with specific metrics
    scores <- score(
      data,
      metrics = list(
        energy_score = energy_score_multivariate
      )
    )
    expect_true(is.data.table(scores))
    expect_true("energy_score" %in% names(scores))

    # Test that scores are numeric
    expect_type(scores$energy_score, "double")
  }
)

test_that(
  "score.forecast_multivariate_sample() creates expected output",
  {
    data <- example_multivariate_sample

    # Test basic scoring and capture snapshot
    scores <- score(data)

    # Snapshot the print output to capture the structure
    expect_snapshot(print(scores))

    # Snapshot the detailed structure
    expect_snapshot({
      cat("Class:", class(scores), "\n")
      cat("Number of rows:", nrow(scores), "\n")
      cat("Number of columns:", ncol(scores), "\n")
      cat(
        "Column names:",
        toString(names(scores)), "\n"
      )
      cat(
        "Energy score range:",
        paste(
          round(range(scores$energy_score, na.rm = TRUE), 4),
          collapse = " to "
        ), "\n"
      )
      cat(
        "Number of non-NA energy scores:",
        sum(!is.na(scores$energy_score)), "\n"
      )
      cat(
        "Sample of energy scores:",
        toString(round(head(scores$energy_score, 5), 4)), "\n"
      )
    })

    # Test with specific metrics and capture snapshot
    scores_specific <- score(
      data,
      metrics = list(
        energy_score = energy_score_multivariate
      )
    )

    expect_snapshot({
      cat("=== Specific Metrics Test ===\n")
      cat("Class:", class(scores_specific), "\n")
      cat("Number of rows:", nrow(scores_specific), "\n")
      cat(
        "Number of columns:", ncol(scores_specific), "\n"
      )
      cat(
        "Column names:",
        toString(names(scores_specific)), "\n"
      )
      cat(
        "Energy score range:",
        paste(
          round(
            range(scores_specific$energy_score, na.rm = TRUE), 4
          ),
          collapse = " to "
        ), "\n"
      )
    })
  }
)

# ==============================================================================
# Error cases for as_forecast_multivariate_sample()
# ==============================================================================
test_that(
  "as_forecast_multivariate_sample() handles errors appropriately",
  {
    data <- as.data.table(example_multivariate_sample)

    # Test with missing required columns
    data_bad <- data[, !"sample_id"]
    expect_error(
      as_forecast_multivariate_sample(
        data_bad,
        joint_across = c("location", "location_name")
      ),
      "Must be a subset of"
    )

    # Test with inconsistent sample lengths within groups
    data_bad <- copy(data)
    data_bad <- rbind(data_bad[1000:1010], data_bad)
    expect_error(
      as_forecast_multivariate_sample(
        data_bad,
        joint_across = c("location", "location_name")
      ),
      "All univariate forecasts"
    )

    # Test with inconsistent sample lengths after object creation
    expect_warning(
      example_multivariate_sample[-(1000:1010), ],
      "Found the following group with an inconsistent"
    )

    # Test that joint_across is required when .mv_group_id is absent
    data_no_group <- data[, !".mv_group_id"]
    expect_error(
      as_forecast_multivariate_sample(data_no_group),
      "joint_across.*must be provided"
    )

    # Test with invalid grouping columns
    expect_error(
      as_forecast_multivariate_sample(
        data,
        joint_across = c("nonexistent_column")
      ),
      "Must be a subset of"
    )
  }
)

test_that("assert_forecast() accepts correct forecast_type for multivariate sample", {
  # The type string used in assert_forecast_type(actual=...) must match
  # what get_forecast_type() returns (i.e. the class name with the
  # "forecast_" prefix stripped). Passing the correct type should not error.
  expect_no_error(
    suppressMessages(
      assert_forecast(
        example_multivariate_sample,
        forecast_type = "multivariate_sample"
      )
    )
  )
})

test_that(
  "score.forecast_multivariate_sample() pairs draws by sample_id",
  {
    forecast <- data.frame(
      model = "m",
      location = rep(c("A", "B"), each = 3),
      sample_id = rep(1:3, times = 2),
      observed = 10,
      predicted = c(1, 10, 20, 1, 10, 20)
    )
    shuffled <- forecast[c(1, 2, 3, 6, 5, 4), ]

    scores_ordered <- score(
      as_forecast_multivariate_sample(forecast, joint_across = "location")
    )
    scores_shuffled <- score(
      as_forecast_multivariate_sample(shuffled, joint_across = "location")
    )
    expect_equal(scores_shuffled, scores_ordered)

    # Also verify non-integer sample_ids and interleaved rows across groups
    forecast_char <- data.frame(
      model = rep(c("m1", "m2"), each = 6),
      location = rep(rep(c("A", "B"), each = 3), times = 2),
      sample_id = rep(c("s2", "s10", "s1"), times = 4),
      observed = 10,
      predicted = c(1, 10, 20, 1, 10, 20, 2, 12, 22, 2, 12, 22)
    )
    interleaved <- forecast_char[c(1, 5, 2, 4, 3, 6, 9, 10, 7, 12, 8, 11), ]
    expect_equal(
      score(
        as_forecast_multivariate_sample(interleaved, joint_across = "location")
      ),
      score(
        as_forecast_multivariate_sample(forecast_char, joint_across = "location")
      )
    )
  }
)

test_that(
  "multivariate sample validation and scoring reject mismatched sample_ids",
  {
    # Same sample count within group, but different sample_ids
    df_mismatch <- data.frame(
      model = "m",
      location = rep(c("A", "B"), each = 3),
      sample_id = c(1, 2, 3, 1, 2, 4),
      observed = 10,
      predicted = c(1, 10, 20, 1, 10, 20)
    )
    expect_error(
      as_forecast_multivariate_sample(df_mismatch, joint_across = "location"),
      "inconsistent `sample_id` values"
    )

    # Subsetting out different sample_ids per unit leaves equal length but
    # mismatched sample_ids
    fc <- as_forecast_multivariate_sample(
      data.frame(
        model = "m",
        location = rep(c("A", "B"), each = 3),
        sample_id = rep(1:3, times = 2),
        observed = 10,
        predicted = c(1, 10, 20, 1, 10, 20)
      ),
      joint_across = "location"
    )
    expect_warning(
      bad_subset <- fc[-c(2, 6), ],
      "inconsistent `sample_id` values"
    )
    expect_error(
      score(bad_subset),
      "inconsistent `sample_id` values"
    )

    # NA values removed during scoring can also create mismatched sample_ids
    fc_na <- suppressWarnings(suppressMessages(
      as_forecast_multivariate_sample(
        data.frame(
          model = "m",
          location = rep(c("A", "B"), each = 3),
          sample_id = rep(1:3, times = 2),
          observed = 10,
          predicted = c(1, NA, 20, 1, 10, NA)
        ),
        joint_across = "location"
      )
    ))
    expect_error(
      score(fc_na),
      "inconsistent `sample_id` values"
    )
  }
)
