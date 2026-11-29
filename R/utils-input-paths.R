# Narrow input checks; these do not replace Camtrap DP schema validation.
.camdp_core_files <- function() {
  c("observations.csv", "deployments.csv", "media.csv", "datapackage.json")
}

.unsafe_windows_filename <- function(names) {
  stem <- tolower(sub("\\..*$", "", names))
  reserved <- c("con", "prn", "aux", "nul", "conin$", "conout$",
                paste0("com", c(1:9, "\u00b9", "\u00b2", "\u00b3")),
                paste0("lpt", c(1:9, "\u00b9", "\u00b2", "\u00b3")))
  grepl("[. ]$", names) | stem %in% reserved
}

.camdp_input_files <- function(paths) {
  vapply(.camdp_core_files(), function(name) {
    matches <- paths[tolower(basename(paths)) == name]
    if (!length(matches)) {
      stop(name, " is not available in the dataset.", call. = FALSE)
    }
    if (length(matches) != 1L) {
      stop("Ambiguous dataset: multiple files named ", name, ".",
           call. = FALSE)
    }
    matches
  }, character(1), USE.NAMES = FALSE)
}

.validate_camdp_zip_manifest <- function(manifest) {
  if (!is.data.frame(manifest) ||
      !all(c("Name", "Length") %in% names(manifest)) || !nrow(manifest) ||
      !is.character(manifest$Name) || anyNA(manifest$Name) ||
      !is.numeric(manifest$Length) || anyNA(manifest$Length) ||
      any(!is.finite(manifest$Length) | manifest$Length < 0)) {
    stop("The ZIP archive has an empty or invalid file inventory.",
         call. = FALSE)
  }
  limits <- c(
    camtrapReport.max_zip_entries = 100000,
    camtrapReport.max_zip_bytes = 20 * 1024^3
  )
  for (name in names(limits)) {
    value <- getOption(name, limits[[name]])
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value <= 0) {
      stop("Option '", name, "' must be a positive finite number.",
           call. = FALSE)
    }
    limits[[name]] <- value
  }
  if (nrow(manifest) > limits[["camtrapReport.max_zip_entries"]]) {
    stop("The ZIP archive exceeds the entry limit; see option ",
         "'camtrapReport.max_zip_entries'.", call. = FALSE)
  }
  if (sum(manifest$Length) > limits[["camtrapReport.max_zip_bytes"]]) {
    stop("The ZIP archive exceeds the declared uncompressed-size limit; ",
         "see option 'camtrapReport.max_zip_bytes'.", call. = FALSE)
  }
  paths <- manifest$Name
  unsafe <- !nzchar(paths) | grepl("^(/|[A-Za-z]:)", paths) |
    grepl("\\", paths, fixed = TRUE) |
    grepl("(^|/)\\.\\.(/|$)", paths) | grepl("[[:cntrl:]:]", paths)
  unsafe <- unsafe | vapply(
    strsplit(paths, "/", fixed = TRUE),
    function(parts) {
      any(.unsafe_windows_filename(parts[!parts %in% c("", ".")]))
    },
    logical(1)
  )
  if (any(unsafe)) {
    stop("The ZIP archive contains an unsafe file path: ",
         toString(paths[unsafe]), call. = FALSE)
  }
  canonical <- vapply(strsplit(paths, "/", fixed = TRUE), function(parts) {
    paste(parts[nzchar(parts) & parts != "."], collapse = "/")
  }, character(1))
  root_entry <- !nzchar(canonical) & paths == "./"
  if (any(!nzchar(canonical) & !root_entry)) {
    stop("The ZIP archive contains an invalid root entry.", call. = FALSE)
  }
  canonical <- tolower(canonical[!root_entry])
  files <- !grepl("/$", paths[!root_entry])
  if (anyDuplicated(canonical)) {
    stop("The ZIP archive contains duplicate file or directory paths.",
         call. = FALSE)
  }
  parents <- unlist(lapply(strsplit(canonical, "/", fixed = TRUE),
                          function(parts) {
    if (length(parts) < 2L) return(character())
    vapply(seq_len(length(parts) - 1L), function(i) {
      paste(parts[seq_len(i)], collapse = "/")
    }, character(1))
  }), use.names = FALSE)
  if (any(canonical[files] %in% parents)) {
    stop("The ZIP archive contains conflicting file and directory paths.",
         call. = FALSE)
  }
  core_files <- .camdp_input_files(paths[!grepl("/$", paths)])
  empty_core <- core_files[manifest$Length[match(core_files, paths)] == 0]
  if (length(empty_core)) {
    stop("The ZIP archive contains zero-byte required files: ",
         toString(empty_core), ".", call. = FALSE)
  }
  invisible(manifest)
}

.check_camdp_zip_metadata <- function(file, manifest) {
  # utils::unzip(list = TRUE) omits external attributes. Read only the central
  # directory, following PKWARE APPNOTE 4.3.12--4.3.16 (including ZIP64).
  invalid <- function() {
    stop("The ZIP central directory is malformed or unsupported.", call. = FALSE)
  }
  size <- file.info(file)$size
  if (length(size) != 1L || is.na(size) || size < 22) invalid()
  con <- base::file(file, "rb")
  on.exit(close(con), add = TRUE)
  read_at <- function(offset, n) {
    if (!is.finite(offset) || offset < 0 || offset + n > size) invalid()
    seek(con, offset, origin = "start")
    out <- readBin(con, "raw", n)
    if (length(out) != n) invalid()
    out
  }
  uint <- function(bytes, start, n) {
    sum(as.numeric(bytes[seq.int(start, length.out = n)]) * 256^(seq_len(n) - 1))
  }
  signature <- function(bytes, value) identical(bytes[1:4], as.raw(value))

  tail_start <- max(0, size - 65557)
  tail <- read_at(tail_start, size - tail_start)
  candidates <- which(tail == as.raw(0x50))
  candidates <- candidates[candidates <= length(tail) - 21L]
  candidates <- candidates[vapply(candidates, function(i) {
    signature(tail[i:(i + 3L)], c(0x50, 0x4b, 0x05, 0x06)) &&
      i + 21L + uint(tail, i + 20L, 2L) == length(tail)
  }, logical(1))]
  if (!length(candidates)) invalid()
  end_offset <- tail_start + tail(candidates, 1L) - 1L
  end <- read_at(end_offset, 22L)
  if (uint(end, 5L, 2L) != 0 || uint(end, 7L, 2L) != 0 ||
      uint(end, 9L, 2L) != uint(end, 11L, 2L)) invalid()
  entries <- uint(end, 11L, 2L)
  directory_size <- uint(end, 13L, 4L)
  directory_offset <- uint(end, 17L, 4L)
  directory_end <- end_offset

  if (end_offset >= 20) {
    locator <- read_at(end_offset - 20, 20L)
    if (signature(locator, c(0x50, 0x4b, 0x06, 0x07))) {
      if (uint(locator, 5L, 4L) != 0 || uint(locator, 17L, 4L) != 1) invalid()
      record_offset <- uint(locator, 9L, 8L)
      record <- read_at(record_offset, 56L)
      if (!signature(record, c(0x50, 0x4b, 0x06, 0x06))) invalid()
      if (uint(record, 5L, 8L) < 44 ||
          record_offset + 12 + uint(record, 5L, 8L) != end_offset - 20 ||
          uint(record, 17L, 4L) != 0 || uint(record, 21L, 4L) != 0 ||
          uint(record, 25L, 8L) != uint(record, 33L, 8L)) invalid()
      entries <- uint(record, 33L, 8L)
      directory_size <- uint(record, 41L, 8L)
      directory_offset <- uint(record, 49L, 8L)
      directory_end <- record_offset
    }
  }
  # Account for a prepended stub in ordinary self-extracting ZIPs, as the
  # internal unzip reader does. Never scan compressed payload for signatures.
  offset <- directory_end - directory_size
  if (entries != nrow(manifest) || directory_size < entries * 46 ||
      offset < directory_offset) invalid()
  for (i in seq_len(nrow(manifest))) {
    if (offset + 46 > directory_end) invalid()
    header <- read_at(offset, 46L)
    if (!signature(header, c(0x50, 0x4b, 0x01, 0x02))) invalid()
    creator <- as.integer(header[6L])
    mode <- as.integer(uint(header, 41L, 2L))
    # Unix and macOS store the POSIX file type in the upper attribute word.
    if (creator %in% c(3L, 19L) && bitwAnd(mode, 61440L) == 40960L) {
      stop("The ZIP archive contains a symbolic-link member: ",
           manifest$Name[i], ".", call. = FALSE)
    }
    offset <- offset + 46 + uint(header, 29L, 2L) +
      uint(header, 31L, 2L) + uint(header, 33L, 2L)
    if (offset > directory_end) invalid()
  }
  # An optional central-directory digital signature may follow the entries.
  if (offset != directory_end) {
    if (offset + 6 > directory_end) invalid()
    trailer <- read_at(offset, 6L)
    if (!signature(trailer, c(0x50, 0x4b, 0x05, 0x05)) ||
        offset + 6 + uint(trailer, 5L, 2L) != directory_end) invalid()
  }
  invisible(NULL)
}

.check_camdp_zip_sizes <- function(directory, manifest) {
  files <- !grepl("/$", manifest$Name)
  info <- file.info(file.path(directory, manifest$Name[files]))
  if (anyNA(info$size) || anyNA(info$isdir) || any(info$isdir)) {
    stop("ZIP extraction did not produce all expected regular files.", call. = FALSE)
  }
  limit <- getOption("camtrapReport.max_zip_bytes", 20 * 1024^3)
  if (sum(info$size) > limit) {
    stop("The ZIP extraction exceeds the actual uncompressed-size limit; ",
         "see option 'camtrapReport.max_zip_bytes'.", call. = FALSE)
  }
  if (any(info$size != manifest$Length[files])) {
    stop("Extracted ZIP file sizes do not match the archive inventory.", call. = FALSE)
  }
  invisible(NULL)
}

.check_camdp_zip_destination <- function(directory, paths, overwrite) {
  link <- Sys.readlink(directory)
  is_link <- !is.na(link) && nzchar(link)
  exists <- file.exists(directory) || dir.exists(directory) || is_link
  if (exists && !overwrite) {
    stop("The ZIP extraction target already exists: ", directory,
         ". Choose another ZIP filename/location or use overwrite = TRUE.",
         call. = FALSE)
  }
  if (exists && (is_link || !dir.exists(directory))) {
    stop("The ZIP extraction target must be a directory, not a file or ",
         "symbolic link: ", directory, call. = FALSE)
  }
  if (!exists) return(invisible(NULL))

  entries <- unique(unlist(lapply(strsplit(paths, "/", fixed = TRUE),
                                 function(parts) {
    parts <- parts[nzchar(parts) & parts != "."]
    vapply(seq_along(parts), function(i) {
      file.path(directory, paste(parts[seq_len(i)], collapse = "/"))
    }, character(1))
  }), use.names = FALSE))
  links <- Sys.readlink(entries)
  if (any(!is.na(links) & nzchar(links))) {
    stop("The ZIP extraction target contains a symbolic-link path.",
         call. = FALSE)
  }
  invisible(NULL)
}

.validate_gui_upload <- function(upload, extensions, multiple = FALSE) {
  if (!is.data.frame(upload) || !nrow(upload) ||
      !all(c("name", "datapath") %in% names(upload)) ||
      (!multiple && nrow(upload) != 1L)) {
    stop("Upload must contain the expected number of named files.",
         call. = FALSE)
  }
  names <- upload$name
  paths <- upload$datapath
  if (!is.character(names) || anyNA(names) || !all(nzchar(names)) ||
      any(names %in% c(".", "..")) ||
      any(grepl("[/\\\\[:cntrl:]:]", names)) ||
      any(.unsafe_windows_filename(names))) {
    stop("Uploaded filenames must be safe basenames without path components.",
         call. = FALSE)
  }
  if (anyDuplicated(tolower(names))) {
    stop("Uploaded filenames must be unique (ignoring case).", call. = FALSE)
  }
  pattern <- paste0("\\.(", paste(extensions, collapse = "|"), ")$")
  if (!all(grepl(pattern, names, ignore.case = TRUE))) {
    stop("Unsupported upload extension; expected ",
         toString(paste0(".", extensions)), ".", call. = FALSE)
  }
  if (!is.character(paths) || anyNA(paths) || !all(nzchar(paths)) ||
      any(!file.exists(paths) | dir.exists(paths))) {
    stop("Uploaded temporary files are missing or are not regular files.",
         call. = FALSE)
  }
  invisible(upload)
}
