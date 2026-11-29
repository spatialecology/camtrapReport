# Small stored ZIPs need neither an external zip program nor symlink privileges.
zip_test_uint <- function(value, n) {
  as.raw(floor(value / 256^(seq_len(n) - 1L)) %% 256)
}

zip_metadata_fixture <- function(path, creator = 3L, mode = 33188L,
                                 extra = character(), zip64 = FALSE,
                                 comment = raw(), prefix = raw()) {
  names <- c(.camdp_core_files(), extra)
  payload <- directory <- raw()
  positions <- numeric(length(names))
  lengths <- numeric(length(names))
  u <- zip_test_uint
  for (i in seq_along(names)) {
    name <- charToRaw(names[i])
    is_dir <- endsWith(names[i], "/")
    data <- if (is_dir) raw() else charToRaw("x")
    crc <- if (is_dir) 0 else 0x8cdc1683 # CRC-32 of "x"
    lengths[i] <- length(data)
    attributes <- if (is_dir) 16877 * 65536 + 16 else mode * 65536
    local <- c(u(0x04034b50, 4), u(20, 2), u(0, 2), u(0, 2),
               u(0, 2), u(33, 2), u(crc, 4), u(length(data), 4),
               u(length(data), 4), u(length(name), 2), u(0, 2), name, data)
    positions[i] <- length(directory)
    central <- c(u(0x02014b50, 4), u(20 + creator * 256, 2), u(20, 2),
                 u(0, 2), u(0, 2), u(0, 2), u(33, 2), u(crc, 4),
                 u(length(data), 4), u(length(data), 4), u(length(name), 2),
                 u(0, 2), u(0, 2), u(0, 2), u(0, 2), u(attributes, 4),
                 u(length(payload), 4), name)
    payload <- c(payload, local)
    directory <- c(directory, central)
  }
  positions <- positions + length(payload)
  trailer <- raw()
  if (zip64) {
    record_offset <- length(payload) + length(directory)
    trailer <- c(u(0x06064b50, 4), u(44, 8), u(45, 2), u(45, 2),
                 u(0, 4), u(0, 4), u(length(names), 8), u(length(names), 8),
                 u(length(directory), 8), u(length(payload), 8),
                 u(0x07064b50, 4), u(0, 4), u(record_offset, 8), u(1, 4))
  }
  end_offset <- length(payload) + length(directory) + length(trailer)
  count <- if (zip64) 65535 else length(names)
  end <- c(u(0x06054b50, 4), u(0, 2), u(0, 2), u(count, 2), u(count, 2),
           u(if (zip64) 0xffffffff else length(directory), 4),
           u(if (zip64) 0xffffffff else length(payload), 4),
           u(length(comment), 2), comment)
  bytes <- c(prefix, payload, directory, trailer, end)
  writeBin(bytes, path)
  list(path = path, bytes = bytes, positions = positions + length(prefix),
       end_offset = end_offset + length(prefix),
       manifest = data.frame(Name = names, Length = lengths))
}

test_that("ZIP metadata accepts ordinary Windows, Unix and macOS members", {
  root <- withr::local_tempdir()
  for (creator in c(0L, 3L, 19L)) {
    fixture <- zip_metadata_fixture(
      file.path(root, paste0(creator, ".zip")), creator = creator,
      mode = if (creator == 0L) 0L else 33188L,
      extra = c("nested/", "nested/notes.txt"),
      comment = charToRaw("ordinary archive comment")
    )
    manifest <- utils::unzip(fixture$path, list = TRUE, unzip = "internal")
    expect_identical(manifest$Name, fixture$manifest$Name)
    expect_silent(.check_camdp_zip_metadata(fixture$path, manifest))
    output <- file.path(root, as.character(creator))
    utils::unzip(fixture$path, exdir = output, unzip = "internal")
    expect_silent(.check_camdp_zip_sizes(output, manifest))
    expect_identical(readLines(file.path(output, "observations.csv"), warn = FALSE), "x")
  }
})

test_that("ZIP metadata ignores incomplete end records in archive comments", {
  root <- withr::local_tempdir()
  signature <- as.raw(c(0x50, 0x4b, 0x05, 0x06))
  comments <- list(c(charToRaw("comment"), signature),
                   c(charToRaw("comment"), signature, raw(24L)))
  # R's internal unzip can mistake these bytes for the actual end record.
  # Check our parser with the known inventory, independently of that reader.
  for (comment in comments) {
    fixture <- zip_metadata_fixture(file.path(root, "comment.zip"),
                                    comment = comment)
    expect_silent(.check_camdp_zip_metadata(fixture$path, fixture$manifest))
    for (creator in c(3L, 19L)) {
      fixture <- zip_metadata_fixture(file.path(root, "link.zip"),
                                      creator = creator, mode = 41471L,
                                      comment = comment)
      expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest),
                   "symbolic-link member", fixed = TRUE)
    }
  }
})

test_that("recognized ZIP symlink members fail before any extraction", {
  root <- withr::local_tempdir()
  original_unzip <- utils::unzip
  local_mocked_bindings(
    unzip = function(zipfile, list = FALSE, ...) {
      if (!list) stop("Extraction must not run")
      original_unzip(zipfile, list = TRUE, ...)
    }, .package = "utils"
  )
  for (creator in c(3L, 19L)) {
    fixture <- zip_metadata_fixture(file.path(root, "survey.zip"),
                                    creator = creator, mode = 41471L)
    expect_error(.read_camdp(fixture$path, path = root),
                 "symbolic-link member: observations.csv", fixed = TRUE)
    expect_false(dir.exists(file.path(root, "survey")))
  }
})

test_that("central directory validation rejects malformed metadata", {
  root <- withr::local_tempdir()
  fixture <- zip_metadata_fixture(file.path(root, "survey.zip"))
  expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest[-1L, ]),
               "central directory is malformed or unsupported", fixed = TRUE)
  changes <- list(
    list(at = fixture$positions[1] + 1L, bytes = as.raw(0)),
    list(at = fixture$positions[1] + 29L, bytes = zip_test_uint(65535, 2L)),
    list(at = fixture$end_offset + 17L, bytes = zip_test_uint(length(fixture$bytes), 4L)),
    list(at = fixture$end_offset + 9L, bytes = zip_test_uint(5, 2L)),
    list(at = fixture$end_offset + 5L, bytes = zip_test_uint(1, 2L))
  )
  for (change in changes) {
    bytes <- fixture$bytes
    bytes[seq.int(change$at, length.out = length(change$bytes))] <- change$bytes
    writeBin(bytes, fixture$path)
    expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest),
                 "central directory is malformed or unsupported", fixed = TRUE)
  }
  writeBin(head(fixture$bytes, -1L), fixture$path)
  expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest),
               "central directory is malformed or unsupported", fixed = TRUE)
})

test_that("ZIP64 metadata and ordinary prepended stubs retain validation", {
  root <- withr::local_tempdir()
  fixture <- zip_metadata_fixture(file.path(root, "zip64.zip"), zip64 = TRUE)
  expect_silent(.check_camdp_zip_metadata(fixture$path, fixture$manifest))
  fixture <- zip_metadata_fixture(file.path(root, "link64.zip"), zip64 = TRUE,
                                  mode = 41471L)
  expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest),
               "symbolic-link member", fixed = TRUE)
  fixture <- zip_metadata_fixture(file.path(root, "stub.zip"),
                                  prefix = charToRaw("prepended stub"))
  expect_silent(.check_camdp_zip_metadata(fixture$path, fixture$manifest))
  fixture <- zip_metadata_fixture(file.path(root, "broken64.zip"), zip64 = TRUE)
  # The locator's ZIP64-record offset must point to a valid record.
  at <- fixture$end_offset - 20L + 9L
  fixture$bytes[at:(at + 7L)] <- zip_test_uint(1, 8L)
  writeBin(fixture$bytes, fixture$path)
  expect_error(.check_camdp_zip_metadata(fixture$path, fixture$manifest),
               "central directory is malformed or unsupported", fixed = TRUE)
})

test_that("actual ZIP sizes are checked before reading imported data", {
  root <- withr::local_tempdir()
  fixture <- zip_metadata_fixture(file.path(root, "survey.zip"))
  original_unzip <- utils::unzip
  local_mocked_bindings(
    unzip = function(zipfile, list = FALSE, exdir = ".", ...) {
      if (list) return(original_unzip(zipfile, list = TRUE, ...))
      paths <- original_unzip(zipfile, exdir = exdir, ...)
      # Simulate extraction producing more bytes than the listed sizes.
      writeBin(raw(8L), file.path(exdir, "observations.csv"))
      paths
    }, .package = "utils"
  )
  withr::local_options(camtrapReport.max_zip_bytes = 4)
  expect_silent(.validate_camdp_zip_manifest(fixture$manifest))
  expect_error(.read_camdp(fixture$path, path = root),
               "actual uncompressed-size limit", fixed = TRUE)
  # Failed extraction validation leaves outputs available for inspection.
  expect_equal(file.info(file.path(root, "survey", "observations.csv"))$size, 8)
})

test_that("extracted sizes exclude unrelated files and detect incomplete outputs", {
  root <- withr::local_tempdir()
  fixture <- zip_metadata_fixture(file.path(root, "survey.zip"))
  output <- file.path(root, "output")
  utils::unzip(fixture$path, exdir = output, unzip = "internal")
  writeBin(raw(100L), file.path(output, "unrelated.txt"))
  withr::local_options(camtrapReport.max_zip_bytes = 4)
  expect_silent(.check_camdp_zip_sizes(output, fixture$manifest))
  writeBin(raw(), file.path(output, "observations.csv"))
  expect_error(.check_camdp_zip_sizes(output, fixture$manifest),
               "file sizes do not match", fixed = TRUE)
  unlink(file.path(output, "observations.csv"))
  expect_error(.check_camdp_zip_sizes(output, fixture$manifest),
               "all expected regular files", fixed = TRUE)
})
