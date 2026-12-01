test_that("seed opt-out uses the caller stream while numeric seeds are unchanged", {
  withr::local_seed(123)
  expected <- runif(4)
  expected_state <- .Random.seed
  set.seed(123)
  expect_identical(.with_preserved_seed("none", runif(4)), expected)
  expect_identical(.Random.seed, expected_state)
  before <- .Random.seed
  expect_identical(.with_preserved_seed(42L, runif(4)),
                   withr::with_seed(42L, runif(4)))
  expect_identical(.Random.seed, before)
  expect_identical(.rem_parameter_key("fox"), "fox")
  expect_identical(.rem_result_key("fox", 2022), "fox_2022")
  expect_match(.rem_parameter_key("fox", seed = "none"), "seed=none", fixed = TRUE)
  expect_match(.rem_result_key("fox", 2022, seed = "none"), "seed=none", fixed = TRUE)
  expect_silent(.validate_rem_settings(10L, "none"))
  expect_error(.validate_rem_settings(10L, NA_integer_), "finite integer")
})

test_that("unseeded REM separates caches and reuses shared models and results", {
  cm <- rem_cache_fixture()
  state <- new.env()
  local_rem_estimators(state)
  local_mocked_bindings(
    .fit_speedmodel = function(data, species, reps) {
      state$draw <- runif(1)
      list(reps = reps)
    }, .package = "camtrapReport"
  )
  withr::local_seed(123)
  before <- .Random.seed
  seeded <- cm$get_REM("Vulpes vulpes")
  expect_identical(.Random.seed, before)
  expect_identical(state$draw, withr::with_seed(42L, runif(1)))
  unseeded <- cm$get_REM("Vulpes vulpes", seed = "none")
  expect_identical(state$draw, withr::with_seed(123L, runif(1)))
  expect_false(identical(.Random.seed, before))
  expect_length(state$fits, 4L) # one radius/angle pair per mode, shared across years
  expect_true(all(vapply(unseeded, function(x) is.na(x$remSeed), logical(1))))
  after <- .Random.seed
  expect_identical(cm$get_REM("Vulpes vulpes", seed = "none"), unseeded)
  expect_identical(cm$get_REM("Vulpes vulpes"), seeded)
  expect_identical(.Random.seed, after)
  expect_length(state$fits, 4L)

  cm$setting$rem_seed <- "none"
  expect_identical(cm$get_REM("Vulpes vulpes"), unseeded)
  cm$setting$eow_rem_seed <- "none"
  expect_message(cm$prepare_REM(), "Calculating annual REM")
  expect_length(state$fits, 8L)
  annual <- cm$get_REM("Vulpes vulpes", "annual", 999L, "none", fit = FALSE)
  expect_length(annual, 2L)
  expect_silent(cm$prepare_REM())
  expect_length(state$fits, 8L)
  key <- .rem_result_key("Vulpes vulpes", 2023, "annual", 999L, "none")
  cm$rem$large_mammals[[key]] <- NULL
  expect_message(cm$prepare_REM(), "Calculating annual REM")
  expect_length(state$fits, 8L) # a missing density retains its fitted parameters
  expect_identical(cm$get_REM("Vulpes vulpes", "annual", 999L, "none"), annual)

  saved <- withr::local_tempfile(fileext = ".rds")
  saveRDS(cm, saved)
  restored <- .upgrade_camreport_class(readRDS(saved))
  expect_identical(restored$get_REM("Vulpes vulpes", seed = 42L), seeded)
  expect_identical(restored$get_REM("Vulpes vulpes", seed = "none"), unseeded)
  expect_identical(restored$setting$eow_rem_seed, "none")
  cm$data$observations$speed <- cm$data$observations$speed * 2
  expect_null(cm$get_REM("Vulpes vulpes", seed = "none", fit = FALSE))
  expect_length(cm$.rem_params, 0L)
  fresh <- rem_cache_fixture()
  fresh$get_REM("Vulpes vulpes", seed = "none")
  expect_false(identical(.Random.seed, after))
})

test_that("unseeded calls do not restore consumed random numbers after errors", {
  withr::local_seed(19)
  runif(1)
  expected <- .Random.seed
  set.seed(19)
  expect_error(.with_preserved_seed("none", { runif(1); stop("failed") }), "failed")
  expect_identical(.Random.seed, expected)
})

test_that("old package methods are refreshed without losing saved caches", {
  cm <- rem_cache_fixture()
  state <- new.env()
  local_rem_estimators(state)
  expected <- cm$get_REM("Vulpes vulpes")
  legacy <- cm$get_REM
  old_text <- gsub(".normalize_rem_seed(seed)", "as.integer(seed)[1]",
                   paste(deparse(body(legacy)), collapse = "\n"), fixed = TRUE)
  legacy_function <- legacy@.Data
  body(legacy_function) <- parse(text = old_text)[[1]]
  legacy@.Data <- legacy_function
  assign("get_REM", legacy, envir = cm)
  updated <- .upgrade_camreport_class(cm)
  expect_true(any(grepl(".normalize_rem_seed", deparse(body(updated$get_REM)), fixed = TRUE)))
  expect_identical(updated$get_REM("Vulpes vulpes"), expected)
  expect_length(state$fits, 2L)
})
