test_that("capture_config creates a valid object", {
  cfg <- capture_config(
    provider = "ellmer",
    model = "test-model",
    temperature = 0,
    seed = 42,
    project = "unit-test"
  )

  expect_s3_class(cfg, "gxp_config")
  expect_equal(cfg$provider, "ellmer")
  expect_equal(cfg$model, "test-model")
  expect_equal(cfg$temperature, 0)
  expect_equal(cfg$seed, 42)
  expect_equal(cfg$project, "unit-test")
  expect_true(nchar(cfg$config_id) > 10)

  expect_output(print(cfg), "gxp_config")
})

test_that("enforce_safe_settings detects issues", {
  safe <- enforce_safe_settings(temperature = 0, seed = 1)
  expect_true(safe$is_safe)
  expect_length(safe$issues, 0)

  unsafe <- enforce_safe_settings(temperature = 0.7, seed = NULL, enforce = FALSE)
  expect_false(unsafe$is_safe)
  expect_gte(length(unsafe$issues), 1)
})

test_that("export_certificate writes JSON and Markdown", {
  tmp <- tempfile()
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)

  cfg <- capture_config(
    provider = "mock",
    model = "m",
    project = "export-test",
    notes = "test notes"
  )

  paths <- export_certificate(cfg, dir = tmp, study_id = "STUDY-X")

  expect_true(file.exists(paths$json))
  expect_true(file.exists(paths$markdown))

  lines <- readLines(paths$markdown)
  expect_true(any(grepl("Configuration Certificate", lines)))
  expect_true(any(grepl("STUDY-X", lines)))
  expect_true(any(grepl("export-test", lines)))
})

test_that("compare_configs detects differences", {
  cfg1 <- capture_config(provider = "a", model = "m1", temperature = 0, seed = 1)
  cfg2 <- capture_config(provider = "a", model = "m1", temperature = 0, seed = 1)
  cfg3 <- capture_config(provider = "a", model = "m2", temperature = 0.5, seed = 2)

  same <- compare_configs(cfg1, cfg2)
  expect_true(same$identical)
  expect_length(same$differences, 0)

  diff <- compare_configs(cfg1, cfg3)
  expect_false(diff$identical)
  expect_gte(length(diff$differences), 2)
})

test_that("check_policy and config_hash work", {
  cfg <- capture_config(
    provider = "ellmer",
    model = "claude-3-5-sonnet",
    temperature = 0,
    seed = 42
  )

  pol <- check_policy(cfg, max_temperature = 0, require_seed = TRUE)
  expect_true(pol$passes)
  expect_length(pol$violations, 0)

  bad <- capture_config(provider = "x", model = "y", temperature = 0.8, seed = NULL)
  pol_bad <- check_policy(bad, enforce = FALSE)
  expect_false(pol_bad$passes)
  expect_gte(length(pol_bad$violations), 1)

  h <- config_hash(cfg)
  expect_true(is.character(h))
  expect_equal(nchar(h), 64)
})
