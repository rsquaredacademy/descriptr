# Input types at the boundary (#166). Unsupported input gets a clear error
# naming what is accepted; every tabular shape gives the data.frame result.

test_that("ds_freq_table() rejects unsupported input types", {

  msg <- "data must be a `data.frame` or `tibble`."

  expect_error(ds_freq_table(input_num_vec()), msg)
  expect_error(ds_freq_table(input_fact_vec()), msg)
  expect_error(ds_freq_table(input_char_vec()), msg)
  expect_error(ds_freq_table(list(fresh = input_num_vec()), fresh), msg)

  # the deprecated alias delegates, so it gets the same clear error
  expect_error(suppressWarnings(ds_freq_cont(input_num_vec(), fresh)), msg)
  expect_error(suppressWarnings(ds_freq_cont(input_fact_vec(), fresh)), msg)
})

test_that("ds_freq_table() gives the data.frame result for every tabular input", {

  ref_f <- ds_freq_table(input_frame(), channel)
  ref_n <- ds_freq_table(input_frame(), fresh, bins = 4)

  for (d in list(input_tibble(), input_grouped())) {
    expect_equal(ds_freq_table(d, channel)$ftable, ref_f$ftable)
    expect_equal(ds_freq_table(d, fresh, bins = 4)$ftable, ref_n$ftable)
  }

  dt <- input_data_table()
  expect_equal(ds_freq_table(dt, channel)$ftable, ref_f$ftable)
  expect_equal(ds_freq_table(dt, fresh, bins = 4)$ftable, ref_n$ftable)

  # ds_freq_cont() (deprecated) forwards to ds_freq_table()
  expect_warning(k <- ds_freq_cont(dt, fresh, bins = 4), "deprecated")
  expect_equal(k$ftable, ref_n$ftable)
})

test_that("ds_std_error() accepts a numeric vector only", {

  msg <- "x must be a numeric vector."

  expect_equal(ds_std_error(input_num_vec()), 602.9377, tolerance = 1e-4)
  expect_equal(ds_std_error(input_num_vec()),
               sd(input_num_vec()) / sqrt(length(input_num_vec())))
  expect_true(is.na(ds_std_error(c(NA_real_, NA_real_))))
  expect_true(is.na(ds_std_error(numeric(0))))

  expect_error(ds_std_error(input_fact_vec()), msg)
  expect_error(ds_std_error(input_char_vec()), msg)
  expect_error(ds_std_error(c(TRUE, FALSE)), msg)
  expect_error(ds_std_error(input_frame()), msg)
  expect_error(ds_std_error(input_tibble()), msg)
  expect_error(ds_std_error(input_grouped()), msg)
  expect_error(ds_std_error(input_data_table()), msg)
})

test_that("data.table input gives the data.frame result", {

  df <- input_frame()
  dt <- input_data_table()

  expect_equal(ds_measures_location(dt, fresh), ds_measures_location(df, fresh))
  expect_equal(ds_measures_variation(dt, fresh), ds_measures_variation(df, fresh))
  expect_equal(ds_measures_symmetry(dt, fresh), ds_measures_symmetry(df, fresh))
  expect_equal(ds_percentiles(dt, fresh), ds_percentiles(df, fresh))
  expect_equal(ds_extreme_obs(dt, fresh), ds_extreme_obs(df, fresh))
  expect_equal(ds_cross_table(dt, channel, region)$ftable,
               ds_cross_table(df, channel, region)$ftable)
  expect_equal(ds_group_summary(dt, channel, fresh)$tidy_stats,
               ds_group_summary(df, channel, fresh)$tidy_stats)
  expect_equal(ds_group_summary_interact(dt, fresh, channel, region),
               ds_group_summary_interact(df, fresh, channel, region))
  expect_equal(ds_screener(dt), ds_screener(df))
  expect_equal(capture.output(ds_summary_stats(dt, fresh)),
               capture.output(ds_summary_stats(df, fresh)))
})
