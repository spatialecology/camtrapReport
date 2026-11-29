test_that("scoped RNG preserves caller state after success and errors", {
  withr::local_seed(321L, .rng_kind = "L'Ecuyer-CMRG")
  before <- get(".Random.seed", envir = globalenv())
  kind <- RNGkind()
  bindings <- ls(globalenv(), all.names = TRUE)
  expected <- withr::with_seed(42L, stats::runif(4))
  expect_identical(.with_preserved_seed(42L, stats::runif(4)), expected)
  expect_identical(get(".Random.seed", envir = globalenv()), before)
  expect_error(.with_preserved_seed(42L, {
    stats::runif(3)
    stop("seeded failure")
  }), "seeded failure")
  expect_identical(get(".Random.seed", envir = globalenv()), before)
  expect_identical(RNGkind(), kind)
  expect_identical(ls(globalenv(), all.names = TRUE), bindings)
  expect_error(.with_preserved_seed(NA_integer_, 1), "finite integer")
})

test_that("scoped RNG leaves an initially unseeded workspace unseeded", {
  withr::local_preserve_seed()
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    rm(".Random.seed", envir = globalenv())
  }
  bindings <- ls(globalenv(), all.names = TRUE)
  expect_length(.with_preserved_seed(42L, stats::runif(2)), 2L)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  expect_error(.with_preserved_seed(42L, stop("seeded failure")), "seeded failure")
  expect_identical(ls(globalenv(), all.names = TRUE), bindings)
})
