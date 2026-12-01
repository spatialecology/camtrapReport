# Functions for generating camtrapReport ecological reports
# Licence: MIT
#--------

setGeneric(
  "report",
  function(object, filename, view, test, profile, format, overwrite = FALSE) {
    base::standardGeneric("report")
  }
)

.generate_report <- function(object, output_file, rmd_file, toc = TRUE) {
  object$generateReport(
    output_file = output_file,
    rmd_file = rmd_file,
    toc = toc
  )
}

.resolve_report_output <- function(
  object,
  filename,
  default_name,
  format,
  format_missing
) {
  if (is.null(filename) || length(filename) == 0L || is.na(filename[1]) ||
      !nzchar(filename[1])) {
    filename <- tempfile(paste0("camtrapReport-", default_name, "-"))
  }
  filename <- as.character(filename)[1]

  extension <- if (grepl("\\.[^.]+$", basename(filename))) {
    tolower(sub("^.*\\.", "", basename(filename)))
  } else {
    ""
  }
  extension_format <- if (extension %in% c("html", "htm")) {
    "html"
  } else if (identical(extension, "pdf")) {
    "pdf"
  } else {
    NULL
  }

  if (isTRUE(format_missing)) {
    format <- extension_format %||% "html"
  } else {
    format <- match.arg(tolower(as.character(format)[1]), c("html", "pdf"))
    if (!is.null(extension_format) && !identical(format, extension_format)) {
      stop(
        "The filename extension and 'format' disagree: .", extension,
        " versus format = '", format, "'."
      )
    }
  }

  supplied_dir <- dirname(filename)
  supplied_stem <- basename(filename)
  if (!is.null(extension_format)) {
    supplied_stem <- sub("\\.[^.]+$", "", supplied_stem)
  }

  explicit_directory <- !identical(filename, basename(filename))
  if (!explicit_directory) {
    supplied_dir <- object$info$directory
    if (!is.character(supplied_dir) || length(supplied_dir) != 1L ||
        is.na(supplied_dir) || !nzchar(supplied_dir)) {
      stop(
        "No valid dataset directory is available. Supply 'filename' ",
        "including an existing output directory.",
        call. = FALSE
      )
    }
  }
  if (!dir.exists(supplied_dir)) {
    stop(
      'The output directory ("', supplied_dir,
      '") does not exist or is not a directory. Supply an existing ',
      "directory in 'filename'.",
      call. = FALSE
    )
  }
  .check_output_directory(supplied_dir)
  out_dir <- normalizePath(supplied_dir, winslash = "/", mustWork = TRUE)

  list(
    stem = file.path(out_dir, supplied_stem),
    format = format,
    output = paste0(file.path(out_dir, supplied_stem), ".", format)
  )
}

.check_report_destination <- function(
  destination, overwrite = FALSE, announce = TRUE
) {
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("'overwrite' must be TRUE or FALSE.", call. = FALSE)
  }
  paths <- c(destination$output, paste0(destination$stem, ".Rmd"))
  if (isTRUE(announce)) {
    message("Report output: ", paths[1], "\nR Markdown source: ", paths[2])
  }
  if (any(dir.exists(paths))) {
    stop("A report output path names an existing directory: ",
         toString(paths[dir.exists(paths)]), call. = FALSE)
  }
  existing <- paths[file.exists(paths)]
  if (!overwrite && length(existing) > 0L) {
    stop(
      "Existing report file(s) would be overwritten: ",
      toString(existing),
      ". Choose a new filename or set overwrite = TRUE explicitly.",
      call. = FALSE
    )
  }
  invisible(paths)
}

.convert_html_to_pdf <- function(html_file, pdf_file) {
  if (!requireNamespace("pagedown", quietly = TRUE)) {
    stop(
      "PDF output requires the optional 'pagedown' package and a supported ",
      "Chrome or Edge browser. Install 'pagedown' and try again.",
      call. = FALSE
    )
  }

  progress <- .report_progress_enabled()
  if (progress) {
    message(
      "[camtrapReport] Starting PDF browser conversion; page-print timeout: ",
      "60 s after browser startup."
    )
  }
  .with_report_stage("PDF conversion/browser resource waits", tryCatch(
    pagedown::chrome_print(
      input = html_file, output = pdf_file, timeout = 60,
      verbose = if (progress) 1 else 0
    ),
    error = function(e) {
      stop(
        "The HTML report was created, but conversion to PDF failed. ",
        "Check Chrome or Edge and page resources (printing timeout: 60 s). ",
        "Original error: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  ))
  normalizePath(pdf_file, winslash = "/", mustWork = TRUE)
}

.open_generated_report <- function(path, format) {
  .with_report_stage("Opening completed report", {
    viewer <- if (identical(format, "html")) getOption("viewer") else NULL
    if (!is.null(viewer)) {
      viewer(path)
    } else {
      utils::browseURL(path)
    }
  })
  invisible(path)
}

.test_profile_report_modules <- function(object, profile, path) {
  entries <- profile@report
  attached_names <- vapply(
    .flatten_attached_sections(object$reportObjects),
    function(x) x@name,
    character(1)
  )
  entries <- entries[entries$module %in% attached_names, , drop = FALSE]
  passed <- logical(nrow(entries))

  for (i in seq_len(nrow(entries))) {
    pool <- .module_pool(object, entries$source[i])
    module <- pool[[entries$module[i]]]
    passed[i] <- isTRUE(.QuickTestReportSection(module, object, path = path))

    info_name <- if (identical(entries$source[i], "report")) {
      "Modules_info"
    } else {
      "Status_modules_info"
    }
    info <- object$reportObjectElements[[info_name]]
    info$tested[info$name == entries$module[i]] <- passed[i]
    object$reportObjectElements[[info_name]] <- info
  }

  entries[passed, , drop = FALSE]
}

#' Generate ecological and data-status reports
#'
#' Generate reports from a [`camReport`][camReport-classes] object. `report()`
#' creates an ecological report, while [status()] creates a data-status report.
#' A named `profile` can select an ordered set of modules immediately before
#' rendering.
#'
#' HTML is the default output. PDF output first renders the existing HTML report
#' and then prints it through a headless Chrome or Edge browser using the
#' optional `pagedown` package. This route preserves modules that contain HTML
#' widgets or HTML-formatted tables. Interactive controls are naturally static
#' in the resulting PDF. PDF output omits the table of contents and excludes
#' modules whose registry entry does not support PDF. The `formats` column
#' shown by [list_Modules()] records module compatibility.
#'
#' @details
#' Output includes the rendered `.html` or `.pdf` file and an `.Rmd` source
#' file with the same stem. The resolved paths are displayed before rendering.
#' An omitted or empty filename uses a unique R-session temporary file.
#' An explicitly supplied filename without a directory uses the object's existing dataset directory;
#' otherwise supply a filename including an existing output directory. Invalid
#' directories cause an error rather than falling back to a different location.
#' Existing report or `.Rmd` files are protected unless `overwrite = TRUE`.
#' Supply a new `filename` for each retained report; use [tempfile()] for a
#' preview.
#'
#' Selected module packages are checked with `requireNamespace()` without
#' automatically attaching them. Bundled modules qualify external functions;
#' custom modules that relied on automatic attachment must use `package::fun()`
#' or otherwise manage their own dependencies explicitly. Module code can still
#' change the search path or other process-wide state. The rendering environment
#' is not a separate R process or a sandbox. Run only modules from sources you
#' trust.
#'
#' `view = TRUE` opens the completed file after rendering; it does not select
#' different modules or dependencies. To inspect a file that was already
#' generated, call `utils::browseURL(report_file)` instead of rendering it
#' again.
#' A failure in the R Markdown `setup` chunk commonly reports a missing package
#' required by the selected modules. Read that original error before using
#' `test = TRUE`: recovery tests only the attached selection, preserves its
#' order, and keeps passing modules whose parent sections also pass. Descendants
#' of failing parents are excluded. A shorter report is an expected diagnostic
#' outcome, not an equivalent successful full report.
#'
#' Use `profile = "default"` or `profile = "EOW"` to select a known report
#' structure explicitly. `section_names()` without a profile lists the complete
#' available module pool, including alternative modules; it is not the same as
#' a profile's selection. Reread corrected source files with
#' `camData(..., update = TRUE)` before rerunning `status()` or `report()`.
#'
#' EOW preserves `object$setting$focus_groups` (singular `setting`); profiles
#' select modules, not species. Import defaults to `large_mammals`; use
#' `object$set_focus_group("wild_mammals")` to select that group. Annual fits
#' require the existing REM inputs within each deployment-start-year subset.
#' Ineligible species-years are skipped and excluded from cached annual output.
#' EOW annual REM estimates are prepared before rendering and cached in `object`.
#' To prepare them explicitly, call `object$prepare_REM()`. Preparation uses
#' 999 replicates and seed 42 by default; configure `object$setting$eow_rem_reps`
#' and `object$setting$eow_rem_seed` to override these EOW-specific settings.
#' Set `object$setting$eow_rem_seed <- "none"` to use the ordinary R RNG stream
#' without package-imposed seeding. For pooled reports use
#' `object$setting$rem_seed <- "none"`. Each mode retains its own cached results;
#' see [camReport-classes] for reuse and fresh-object behaviour.
#' Completed species-year fits are reused, including after `saveRDS()` and
#' `readRDS()`. Missing fits are retried at the next preparation, with a warning
#' identifying unavailable species-years. Changes to source tables invalidate
#' the REM caches; `camData(..., update = TRUE)` creates a fresh object.
#' Annual preparation is not performed during ordinary data import. General
#' reports retain pooled REM parameters and their existing defaults.
#'
#' Apart from the destination notice, rendering is quiet by default. Set
#' `options(camtrapReport.progress = TRUE)`
#' to show console progress for module construction, individual chunks, HTML
#' rendering, PDF conversion, and opening the completed file. Timings include
#' elapsed time and CPU time in the current R process; Pandoc and browser CPU
#' time is not included in the latter. The last started chunk identifies where
#' a long-running computation is executing. PDF page loading and printing use
#' a 60-second timeout after browser startup; analytical computations are not
#' interrupted by that timeout.
#'
#' @param object A [`camReport`][camReport-classes] object created by
#'   [camData()].
#' @param filename An optional output filename or path. A `.html` or `.pdf`
#'   extension selects the format when `format` is omitted. Without an
#'   extension, `.html` is appended. Omitted filenames use temporary output.
#' @param view A logical value (default `FALSE`) specifying whether to open the
#'   generated report.
#' @param test A logical value (default `FALSE`). If `TRUE`, ecological report
#'   modules are tested when HTML rendering fails.
#' @param profile An optional profile name or `reportProfile` object. When
#'   omitted, the sections currently attached to `object` are rendered.
#' @param format Output format, either `"html"` or `"pdf"`. The default is
#'   inferred from `filename`, falling back to `"html"`.
#' @param overwrite A logical value (default `FALSE`). Set to `TRUE` explicitly
#'   to replace existing output and `.Rmd` files with the selected stem.
#'
#' @return Invisibly returns the generated report path.
#'
#' @seealso [reportProfile()], [sections()], [section_names()], [camData()]
#' @family report generation
#'
#' @usage
#' report(object, filename, view, test, profile, format, overwrite = FALSE)
#'
#' status(object, filename, view, profile, format, overwrite = FALSE)
#' @name report
#' @aliases report status report,camReport-method status,camReport-method
#'
#' @examples
#' \donttest{
#' if (rmarkdown::pandoc_available()) {
#' # A small import example; see the vignettes for full analytical reports.
#' source_dataset <- system.file(
#'   "external", "example-small", package = "camtrapReport"
#' )
#' example_dataset <- tempfile("camtrapReport-example-")
#' dir.create(example_dataset)
#' invisible(file.copy(
#'   list.files(source_dataset, full.names = TRUE),
#'   example_dataset,
#'   recursive = TRUE
#' ))
#' cm <- camData(example_dataset)
#' cm <- sections(cm, "introduction")
#' report_file <- report(
#'   cm,
#'   filename = tempfile("camtrapReport-report-"),
#'   view = FALSE
#' )
#' file.exists(report_file)
#' unlink(c(report_file, sub("\\.html$", ".Rmd", report_file)), force = TRUE)
#' unlink(example_dataset, recursive = TRUE, force = TRUE)
#' }
#' }
setMethod(
  "report",
  signature(object = "camReport"),
  function(
    object,
    filename = NULL,
    view = FALSE,
    test = FALSE,
    profile = NULL,
    format = c("html", "pdf"),
    overwrite = FALSE
  ) {
    if (missing(filename)) filename <- NULL
    if (missing(view)) view <- FALSE
    if (missing(test)) test <- FALSE
    if (missing(profile)) profile <- NULL
    format_missing <- missing(format)
    destination <- .resolve_report_output(
      object = object,
      filename = filename,
      default_name = "report",
      format = format,
      format_missing = format_missing
    )
    .check_report_destination(destination, overwrite = overwrite)

    if (!identical(object$info$report_sections_revision, 2L)) {
      object <- .upgrade_camreport_analysis(object, warn_sections = FALSE)
    }
    profile_value <- NULL
    if (!is.null(profile)) {
      profile_value <- .resolve_profile(profile, object)
      .apply_profile(object, profile_value, report_type = "report")
    }

    selected_objects <- object$reportObjects

    restore_report_objects <- function() {
      object$reportObjects <- selected_objects
    }

    on.exit(restore_report_objects(), add = TRUE)
    .prepare_attached_modules_for_format(
      object,
      report_type = "report",
      format = destination$format
    )

    attached <- .flatten_attached_sections(object$reportObjects)
    annual_modules <- c("population_densities_eow", "model_parameters_eow")
    if (any(vapply(attached, function(x) x@name %in% annual_modules, logical(1)))) {
      .with_report_stage("Annual REM preparation", object$prepare_REM())
    }

    html_file <- if (identical(destination$format, "html")) {
      destination$output
    } else {
      tempfile("camtrapReport-pdf-source-", fileext = ".html")
    }
    if (identical(destination$format, "pdf")) {
      on.exit(unlink(html_file, force = TRUE), add = TRUE)
    }

    rendered <- try(
      .generate_report(
        object = object,
        output_file = html_file,
        rmd_file = paste0(destination$stem, ".Rmd"),
        toc = identical(destination$format, "html")
      ),
      silent = TRUE
    )

    if (inherits(rendered, "try-error")) {
      if (!isTRUE(test)) {
        message(
          "Report generation is stopped because of an error; add ",
          "`test = TRUE` ",
          "to identify and exclude modules that cause an error."
        )
        return(rendered)
      }

      message("\nTesting of modules is started....")
      temp_path <- tempfile("camtrapReport-module-test-")
      if (!dir.create(temp_path, recursive = TRUE, showWarnings = FALSE)) {
        stop("Could not create a temporary directory for module testing.")
      }
      on.exit(unlink(temp_path, recursive = TRUE, force = TRUE), add = TRUE)

      if (!is.null(profile_value)) {
        passed <- .test_profile_report_modules(
          object,
          profile_value,
          path = temp_path
        )
        passed <- .prune_profile_selection(passed, object)
        if (nrow(passed) == 0L) {
          stop("No modules in the selected profile passed module testing.")
        }
        .attach_profile_entries(object, passed, report_type = "report")
      } else {
        selected <- .flatten_attached_sections(object$reportObjects)
        passing <- list()
        for (module in selected) {
          parent <- .norm_parent(module@parent)
          if (!identical(parent, ".root") &&
              !parent %in% names(passing)) {
            next
          }

          # Use cached tests only for an unchanged, unambiguous pool module.
          sources <- c("report", "status")
          same <- vapply(sources, function(source) {
            original <- .module_pool(object, source)[[module@name]]
            !is.null(original) &&
              identical(original@title, module@title) &&
              identical(original@txt, module@txt) &&
              identical(original@Rchunk, module@Rchunk)
          }, logical(1))
          info_name <- if (sum(same) == 1L) {
            if (identical(sources[same], "report")) {
              "Modules_info"
            } else {
              "Status_modules_info"
            }
          } else {
            NULL
          }
          info <- if (!is.null(info_name)) {
            object$reportObjectElements[[info_name]]
          } else {
            NULL
          }
          row <- match(module@name, info$name)
          result <- if (length(row) == 1L && !is.na(row) &&
                        "tested" %in% names(info)) {
            info$tested[row]
          } else {
            NA
          }
          if (length(result) != 1L || is.na(result)) {
            result <- .QuickTestReportSection(
              module, object, path = temp_path
            )
            if (length(row) == 1L && !is.na(row)) {
              info$tested[row] <- isTRUE(result)
              object$reportObjectElements[[info_name]] <- info
            }
          }
          if (isTRUE(result)) passing[[module@name]] <- module
        }
        if (length(passing) == 0L) {
          stop("No ecological report modules passed module testing.")
        }
        object$reportObjects <- list()
        for (module in passing) object$addReportObject(module)
      }

      message(
        "\nTesting is done; passing modules are attached and report ",
        "generation is restarted."
      )
      return(report(
        object,
        filename = destination$stem,
        view = view,
        test = FALSE,
        profile = NULL,
        format = destination$format,
        # The initial preflight already protected existing user files. Reuse
        # the Rmd created by this same failed rendering attempt.
        overwrite = TRUE
      ))
    }

    if (identical(destination$format, "pdf")) {
      .convert_html_to_pdf(html_file, destination$output)
    }

    if (isTRUE(view)) {
      if (.report_progress_enabled()) {
        message(
          "Report generated at: ",
          normalizePath(destination$output, winslash = "/", mustWork = FALSE)
        )
      }
      .open_generated_report(destination$output, destination$format)
    }

    invisible(destination$output)
  }
)
