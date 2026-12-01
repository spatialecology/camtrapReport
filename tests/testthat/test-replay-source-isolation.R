replay_template <- function() {
  readLines(system.file("reproducibility", "reproduce.R", package = "camtrapReport"),
            warn = FALSE)
}

test_that("replay resolves the escaped file argument exposed by Unix R", {
  root <- withr::local_tempdir(pattern = "replay with spaces ")
  script <- file.path(root, "reproduce.R")
  file.create(script)
  template <- replay_template()
  prefix <- template[seq_len(grep("^  manifest_file <-", template) - 1L)]
  scope <- list2env(list(
    sys.frames = function() list(),
    commandArgs = function(...) paste0("--file=", gsub(" ", "~+~", script, fixed = TRUE)),
    .Platform = list(OS.type = "unix")
  ), parent = baseenv())
  expect_identical(eval(parse(text = c(prefix, "  bundle", "})")), scope),
                   normalizePath(root, winslash = "/", mustWork = TRUE))
})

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
  unlink(file.path(root, "probe.rds"))
  withr::local_envvar(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  log <- system2(file.path(R.home("bin"), "Rscript"),
                 c("--vanilla", shQuote(script)), stdout = TRUE, stderr = TRUE)
  expect_null(attr(log, "status"))
  expect_true(any(grepl("Replay child completed", log, fixed = TRUE)))
  expect_true(file.exists(file.path(root, "probe.rds")))
  succeed()
})

test_that("sourced replay forwards child errors and restores its environment", {
  root <- withr::local_tempdir(pattern = "failed replay with spaces ")
  script <- file.path(root, "reproduce.R")
  writeLines(replay_template(), script)
  withr::local_envvar(R_LIBS = NA_character_)
  withr::local_seed(123)
  before <- as.list(.GlobalEnv, all.names = TRUE)
  log <- character()
  err <- withCallingHandlers(
    tryCatch(suppressWarnings(source(script)), error = identity),
    message = function(m) {
      log <<- c(log, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "exit status 1", fixed = TRUE)
  expect_match(paste(log, collapse = "\n"), "Missing bundle file: manifest.rds", fixed = TRUE)
  expect_true(identical(as.list(.GlobalEnv, all.names = TRUE), before))
  expect_true(is.na(Sys.getenv("R_LIBS", unset = NA_character_)))
})
