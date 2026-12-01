replay_template <- function() {
  readLines(system.file("reproducibility", "reproduce.R", package = "camtrapReport"),
            warn = FALSE)
}

test_that("sourced replay isolates state and inherits library paths", {
  root <- withr::local_tempdir(pattern = "replay with spaces ")
  lib <- file.path(root, "library with spaces")
  dir.create(lib)
  withr::local_libpaths(c(lib, .libPaths()))
  withr::local_envvar(R_LIBS = "original value")
  withr::local_preserve_seed()
  script <- file.path(root, "reproduce.R")
  template <- replay_template()
  # Exercise the actual launcher with a lightweight child payload instead of
  # rendering reports. The child deliberately changes its own global state.
  prefix <- template[seq_len(grep("^  manifest_file <-", template) - 1L)]
  writeLines(c(prefix,
    '  assign("replay_child_only", TRUE, envir = .GlobalEnv)',
    '  set.seed(319)',
    '  saveRDS(list(pid = Sys.getpid(), libs = .libPaths(),',
    '    available = requireNamespace("testthat", quietly = TRUE),',
    '    draw = runif(1)), file.path(bundle, "probe.rds"))',
    '  message("Replay child completed")',
    '})'), script)

  for (has_seed in c(TRUE, FALSE)) {
    if (has_seed) set.seed(123)
    else if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
    before <- as.list(.GlobalEnv, all.names = TRUE)
    kind <- RNGkind()
    messages <- character()
    withCallingHandlers(source(script), message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
    after <- as.list(.GlobalEnv, all.names = TRUE)
    stopifnot(identical(after, before))
    stopifnot(any(grepl("Replay child completed", messages, fixed = TRUE)),
              identical(RNGkind(), kind),
              identical(Sys.getenv("R_LIBS"), "original value"))
    probe <- readRDS(file.path(root, "probe.rds"))
    stopifnot(!identical(probe$pid, Sys.getpid()),
              identical(probe$libs, .libPaths()), probe$available,
              identical(probe$draw, withr::with_seed(319, runif(1))))
  }
  succeed()
})

test_that("sourced replay forwards child errors and restores its environment", {
  root <- withr::local_tempdir(pattern = "failed replay with spaces ")
  script <- file.path(root, "reproduce.R")
  writeLines(replay_template(), script)
  withr::local_envvar(R_LIBS = NA_character_)
  withr::local_seed(123)
  before <- as.list(.GlobalEnv, all.names = TRUE)
  expect_message(
    expect_error(suppressWarnings(source(script)), "exit status 1"),
    "Missing bundle file: manifest.rds"
  )
  expect_true(identical(as.list(.GlobalEnv, all.names = TRUE), before))
  expect_true(is.na(Sys.getenv("R_LIBS", unset = NA_character_)))
})
