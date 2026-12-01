# Functions for reading Camtrap DP datasets and creating camReport objects
# Licence: MIT
#--------

.parse_cam_datetime <- function(x, tz = "UTC") {
  if (inherits(x, "POSIXct")) {
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(as.POSIXct(x, tz = tz))
  }

  if (is.null(x)) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = tz))
  }

  x_chr <- trimws(as.character(x))
  x_chr[x_chr %in% c("", "NA", "NaN", "NULL", "null")] <- NA_character_

  out <- as.POSIXct(
    rep(NA_real_, length(x_chr)),
    origin = "1970-01-01",
    tz = tz
  )

  x_try <- x_chr
  x_try <- gsub("Z$", "+0000", x_try)
  x_try <- gsub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", x_try)

  formats <- c(
    "%Y-%m-%dT%H:%M:%OS%z",
    "%Y-%m-%d %H:%M:%OS%z",
    "%Y/%m/%dT%H:%M:%OS%z",
    "%Y/%m/%d %H:%M:%OS%z",
    "%Y-%m-%dT%H:%M:%OS",
    "%Y-%m-%d %H:%M:%OS",
    "%Y/%m/%dT%H:%M:%OS",
    "%Y/%m/%d %H:%M:%OS",
    "%Y-%m-%dT%H:%M%z",
    "%Y-%m-%d %H:%M%z",
    "%Y-%m-%dT%H:%M",
    "%Y-%m-%d %H:%M",
    "%Y/%m/%dT%H:%M",
    "%Y/%m/%d %H:%M",
    "%Y-%m-%d",
    "%Y/%m/%d"
  )

  for (fmt in formats) {
    missing_i <- is.na(out) & !is.na(x_try)
    if (!any(missing_i)) {
      break
    }

    parsed <- suppressWarnings(
      as.POSIXct(x_try[missing_i], format = fmt, tz = tz)
    )

    ok <- !is.na(parsed)
    out[which(missing_i)[ok]] <- parsed[ok]
  }

  missing_i <- is.na(out) & !is.na(x_chr)

  if (any(missing_i) && .require("lubridate")) {
    parsed <- suppressWarnings(
      .eval(
        'lubridate::parse_date_time(
        x_chr[missing_i],
        orders = c(
          "ymd HMS z", "ymd HMS",
          "ymd HM z",  "ymd HM",
          "ymd z",     "ymd",
          "Ymd HMS z", "Ymd HMS"
        ),
        tz = tz,
        quiet = TRUE
      )',
        environment()
      )
    )

    ok <- !is.na(parsed)
    out[which(missing_i)[ok]] <- as.POSIXct(parsed[ok], tz = tz)
  }

  out
}

#--------

.getSequences <- function(media) {
  if (!.require("data.table")) {
    stop("The data.table package is not installed; please install it first.")
  }

  sequences <- .eval(
    'media |>
    dplyr::distinct() |> 
    dplyr::select(deploymentID, sequenceID, timestamp, captureMethod) |> 
    data.table::data.table(key = "sequenceID")',
    environment()
  )

  sequences <- sequences[!is.na(sequences$sequenceID), ]

  # summarize per key
  sequences <- .eval(
    "sequences[, list(deploymentID = unique(deploymentID),
                                captureMethod = unique(captureMethod),
                                start = min(timestamp),
                                end = max(timestamp),
                                nrphotos = length(timestamp)),
                         by = sequenceID]",
    environment()
  )

  # convert to tibble, arrange, and convert start/end to interval object
  sequences <- .eval(
    "sequences |>
    dplyr::as_tibble() |>
    dplyr::arrange(deploymentID, sequenceID) |> 
    dplyr::mutate(sequence_interval = lubridate::interval(start, end)) |> 
    dplyr::relocate(sequence_interval, .before =  start) |> 
    dplyr::select(-start, -end)",
    environment()
  )

  as.data.frame(sequences)
}
#--------

.get_Taxonomic_DF <- function(x) {
  w <- vapply(
    x,
    function(z) {
      length(names(z$vernacularNames))
    },
    integer(1)
  )

  result <- if (all(w == 0)) {
    dplyr::bind_rows(lapply(x, function(z) {
      .x <- strsplit(z$taxonID, "/", fixed = TRUE)[[1]]

      .x <- data.frame(
        taxonID = .x[length(.x)],
        scientificName = z$scientificName,
        family = z$family,
        order = z$order,
        class = NA,
        taxonRank = z$taxonRank,
        stringsAsFactors = FALSE
      )

      source_class <- .taxonomy_scalar(z$class)
      if (!is.na(source_class)) .x$class <- source_class

      if (length(z$vernacularNames) > 0) {
        .x[["vernacularNames"]] <- z$vernacularNames
      } else {
        .x[["vernacularNames"]] <- NA
      }

      .x
    }))
  } else if (any(w > 0)) {
    .w <- max(w, na.rm = TRUE)

    .tmp <- unlist(lapply(x, function(z) {
      names(z$vernacularNames)
    }))

    if (length(unique(.tmp[!is.na(.tmp)])) > .w) {
      n <- rep(NA, .w)

      for (i in seq_len(.w)) {
        vernacular_name <- vapply(
          x,
          function(z) {
            language <- names(z$vernacularNames)[i]
            if (length(language)) language else NA_character_
          },
          character(1)
        )
        n[i] <- names(sort(table(vernacular_name), decreasing = TRUE))[1]
      }
    } else {
      ww <- which.max(w)
      n <- names(x[[ww]]$vernacularNames)
    }

    .xx <- data.frame(
      taxonID = "",
      scientificName = "",
      family = "",
      order = "",
      class = NA,
      taxonRank = "",
      stringsAsFactors = FALSE
    )

    if (length(n) > 0) {
      .n <- paste0("vernacularNames.", n)
      for (i in seq_along(.n)) {
        .xx[[.n[i]]] <- ""
      }
    }

    dplyr::bind_rows(lapply(x, function(z) {
      .x <- .xx

      .tmp <- strsplit(z$taxonID, "/", fixed = TRUE)[[1]]
      .x$taxonID <- .tmp[length(.tmp)]
      .x$scientificName <- z$scientificName
      .x$family <- z$family
      .x$order <- z$order
      source_class <- .taxonomy_scalar(z$class)
      if (!is.na(source_class)) .x$class <- source_class
      .x$taxonRank <- z$taxonRank

      if (length(z$vernacularNames) > 0) {
        if (!is.null(names(z$vernacularNames))) {
          .n <- names(z$vernacularNames)

          for (i in seq_along(.n)) {
            col_name <- paste0("vernacularNames.", .n[i])
            if (col_name %in% names(.x)) {
              .x[[col_name]] <- z$vernacularNames[[i]]
            }
          }
        } else {
          for (i in seq_along(z$vernacularNames)) {
            if ((6 + i) <= ncol(.x)) {
              .x[[6 + i]] <- z$vernacularNames[[i]]
            }
          }
        }
      }

      .x
    }))
  } else {
    data.frame()
  }

  # Preserve additional classification ranks, not arbitrary observation fields.
  ranks <- c("kingdom", "phylum", "subphylum", "superclass", "subclass",
             "infraclass", "superorder", "suborder", "infraorder",
             "superfamily", "subfamily", "tribe", "subtribe", "genus",
             "subgenus", "specificEpithet", "infraspecificEpithet",
             "taxonomicStatus")
  extra <- intersect(ranks, unique(unlist(lapply(x, names))))
  for (field in extra) {
    values <- lapply(x, function(z) z[[field]])
    if (all(vapply(values, function(z) {
      is.null(z) || (is.atomic(z) && length(z) == 1L)
    }, logical(1)))) {
      result[[field]] <- vapply(values, .taxonomy_scalar, character(1))
    }
  }
  result
}

#--------

.read_camdp <- function(
  file, path = NULL, tz = "", enrich_taxonomy = FALSE, overwrite = FALSE
) {
  if (!is.logical(enrich_taxonomy) || length(enrich_taxonomy) != 1L ||
      is.na(enrich_taxonomy)) {
    stop("'enrich_taxonomy' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("'overwrite' must be TRUE or FALSE.", call. = FALSE)
  }
  if (!.require("jsonlite")) {
    stop("The jsonlite package is not installed; please install it first.")
  }

  if (!.require("data.table")) {
    stop("The data.table package is not installed; please install it first.")
  }

  if (is.null(tz) || length(tz) == 0 || is.na(tz) || !nzchar(tz)) {
    tz <- "UTC"
  }

  .d <- list()

  if (.isZip(file)) {
    manifest <- tryCatch(
      utils::unzip(file, list = TRUE, unzip = "internal"),
      error = function(e) {
        stop("Could not read the ZIP archive: ", conditionMessage(e),
             call. = FALSE)
      }
    )
    .validate_camdp_zip_manifest(manifest)
    zip_stem <- sub("\\.zip$", "", basename(file), ignore.case = TRUE)
    if (!nzchar(zip_stem) || zip_stem %in% c(".", "..")) {
      stop("The ZIP filename must have a nonempty dataset name.",
           call. = FALSE)
    }
    if (!is.null(path) && is.character(path)) {
      .path <- file.path(
        path.expand(path),
        zip_stem
      )
    } else {
      stop("ZIP import requires an explicit extraction parent directory: ",
           "camData(data, path = output_dir). Use a persistent directory ",
           "to keep saved objects usable across R sessions.", call. = FALSE)
    }
    .check_output_directory(dirname(.path))

    .check_camdp_zip_destination(.path, manifest$Name, overwrite)
    .check_camdp_zip_metadata(file, manifest)
    file <- utils::unzip(file, exdir = .path, overwrite = overwrite,
                         unzip = "internal")
    .check_camdp_zip_sizes(.path, manifest)
  } else if (dir.exists(file)) {
    core_files <- c(
      "datapackage.json",
      "deployments.csv",
      "observations.csv"
    )

    if (all(core_files %in% tolower(dir(file)))) {
      .path <- file
      file <- dir(file, full.names = TRUE)
    } else {
      if (any(core_files %in% tolower(dir(file)))) {
        required_files <- c(core_files, "media.csv")
        .w <- !required_files %in% tolower(dir(file))

        stop(
          "The standard data files (",
          toString(required_files[.w]),
          ") are not available in the specified folder."
        )
      } else {
        stop(
          "The specified folder does not have the standard Camtrap DP files."
        )
      }
    }
  } else {
    stop("The specified input is not a zip file or a directory.")
  }

  .input_files <- .camdp_input_files(file)
  if (any(!file.exists(.input_files) | dir.exists(.input_files))) {
    stop("The required Camtrap DP resources must be existing regular files.",
         call. = FALSE)
  }
  .source_metadata <- .capture_camdata_source_metadata(.path, .input_files)
  .d$observations <- as.data.frame(data.table::fread(.input_files[1], tz = tz))
  .d$deployments <- as.data.frame(data.table::fread(.input_files[2], tz = tz))
  .d$media <- as.data.frame(data.table::fread(.input_files[3], tz = tz))
  .js <- jsonlite::read_json(.input_files[4])

  if ("deploymentStart" %in% names(.d$deployments)) {
    .d$deployments$deploymentStart <- .parse_cam_datetime(
      .d$deployments$deploymentStart,
      tz = tz
    )
  }

  if ("deploymentEnd" %in% names(.d$deployments)) {
    .d$deployments$deploymentEnd <- .parse_cam_datetime(
      .d$deployments$deploymentEnd,
      tz = tz
    )
  }

  if ("timestamp" %in% names(.d$media)) {
    .d$media$timestamp <- .parse_cam_datetime(.d$media$timestamp, tz = tz)
  }

  if ("eventStart" %in% names(.d$observations)) {
    .d$observations$eventStart <- .parse_cam_datetime(
      .d$observations$eventStart,
      tz = tz
    )
  }

  if ("eventEnd" %in% names(.d$observations)) {
    .d$observations$eventEnd <- .parse_cam_datetime(
      .d$observations$eventEnd,
      tz = tz
    )
  }

  if ("classificationTimestamp" %in% names(.d$observations)) {
    .d$observations$classificationTimestamp <- .parse_cam_datetime(
      .d$observations$classificationTimestamp,
      tz = tz
    )
  }

  .d$locations <- unique(
    .d$deployments[, c("locationID", "locationName", "longitude", "latitude")]
  )

  .d$deployments <- .d$deployments[,
    -which(
      colnames(.d$deployments) %in%
        c("locationName", "longitude", "latitude")
    ),
    drop = FALSE
  ]

  .d$deployments$Year <- .getYear(.d$deployments$deploymentStart)

  .d$deployments <- .eval(
    ".d$deployments |>
    dplyr::mutate(
      deployment_interval = lubridate::interval(deploymentStart, deploymentEnd),
      deployment_interval = lubridate::int_standardize(deployment_interval)
    ) |>
    dplyr::relocate(deployment_interval, .before = deploymentStart)",
    environment()
  )

  if (!"observationLevel" %in% names(.d$observations)) {
    .d$observations$observationLevel <- NA_character_
  }

  needed_obs_cols <- c(
    "eventID",
    "individualID",
    "individualPositionRadius",
    "individualPositionAngle",
    "eventStart",
    "eventEnd",
    "mediaID"
  )

  for (cc in needed_obs_cols) {
    if (!cc %in% names(.d$observations)) {
      .d$observations[[cc]] <- NA
    }
  }

  .media.obs <- .d$observations[
    .d$observations$observationLevel == "media",
    ,
    drop = FALSE
  ]

  if (nrow(.media.obs) > 0) {
    obs_first_radius_angle <- .eval(
      '.media.obs |>
      dplyr::filter(
        !is.na(individualPositionRadius),
        !is.na(individualPositionAngle)
      ) |>
      dplyr::group_by(eventID, individualID) |>
      dplyr::slice_min(eventStart, n = 1, with_ties = FALSE) |>
      dplyr::ungroup() |>
      dplyr::select(
        dplyr::all_of(c(
          "eventID",
          "individualID",
          "individualPositionRadius",
          "individualPositionAngle"
        ))
      ) |>
      dplyr::rename_with(
        ~ paste0("media_", .x),
        dplyr::starts_with("individualPosition")
      )',
      environment()
    )
  } else {
    obs_first_radius_angle <- data.frame(
      eventID = character(),
      individualID = character(),
      media_individualPositionRadius = numeric(),
      media_individualPositionAngle = numeric(),
      stringsAsFactors = FALSE
    )
  }

  .obs <- .d$observations[
    .d$observations$observationLevel == "event",
    ,
    drop = FALSE
  ]

  if (nrow(.obs) == 0) {
    .obs <- .d$observations
  }

  .obs <- .eval(
    '.obs |>
    dplyr::left_join(
      obs_first_radius_angle,
      by = c("eventID", "individualID")
    ) |>
    dplyr::mutate(
      individualPositionAngle = dplyr::if_else(
        is.na(individualPositionAngle),
        media_individualPositionAngle,
        individualPositionAngle
      ),
      individualPositionRadius = dplyr::if_else(
        is.na(individualPositionRadius),
        media_individualPositionRadius,
        individualPositionRadius
      )
    ) |>
    dplyr::select(
      -dplyr::any_of(c(
        "media_individualPositionAngle",
        "media_individualPositionRadius"
      ))
    )',
    environment()
  )

  .d$observations <- .obs

  rm(.obs, obs_first_radius_angle)

  if ("classificationTimestamp" %in% names(.d$observations)) {
    .d$observations$observation_timestamp <-
      .d$observations$classificationTimestamp
    .d$observations$classificationTimestamp <- NULL
  } else {
    .d$observations$observation_timestamp <- as.POSIXct(
      rep(NA_real_, nrow(.d$observations)),
      origin = "1970-01-01",
      tz = tz
    )
  }

  if ("cameraSetupType" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "cameraSetupType"
    ] <- "cameraSetup"
  } else {
    .d$observations$cameraSetup <- NA
  }

  if ("individualSpeed" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "individualSpeed"
    ] <- "speed"
  }

  if ("individualPositionRadius" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "individualPositionRadius"
    ] <- "radius"
  }

  if ("individualPositionAngle" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "individualPositionAngle"
    ] <- "angle"
  }

  .w <- grep("^bbox", colnames(.d$observations))
  if (length(.w) > 0) {
    .d$observations <- .d$observations[, -.w, drop = FALSE]
  }

  if (!"taxonID" %in% colnames(.d$observations)) {
    .d$observations$taxonID <- NA_character_
  }

  if (!"taxonIDReference" %in% colnames(.d$observations)) {
    .d$observations$taxonIDReference <- NA_character_
  }

  if ("classificationProbability" %in% colnames(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "classificationProbability"
    ] <- "classificationConfidence"
  }

  if (!"mediaID" %in% names(.d$observations)) {
    .d$observations$mediaID <- NA_character_
  }

  .d$observations$mediaID <- ifelse(
    .d$observations$mediaID == "",
    NA,
    .d$observations$mediaID
  )

  .event_obs <- .d$observations[
    is.na(.d$observations$mediaID) & !is.na(.d$observations$eventID),
    c("eventID", "deploymentID", "eventStart", "eventEnd"),
    drop = FALSE
  ]

  .event_obs$eventStart <- .parse_cam_datetime(.event_obs$eventStart, tz = tz)
  .event_obs$eventEnd <- .parse_cam_datetime(.event_obs$eventEnd, tz = tz)

  if ("eventID" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "eventID"
    ] <- "sequenceID"
  } else {
    .d$observations$sequenceID <- NA
  }

  if ("eventStart" %in% names(.d$observations)) {
    colnames(.d$observations)[
      colnames(.d$observations) == "eventStart"
    ] <- "timestamp"
  }

  if (!"timestamp" %in% names(.d$observations)) {
    .d$observations$timestamp <- as.POSIXct(
      rep(NA_real_, nrow(.d$observations)),
      origin = "1970-01-01",
      tz = tz
    )
  }

  .d$observations$timestamp <- .parse_cam_datetime(
    .d$observations$timestamp,
    tz = tz
  )

  if (nrow(.event_obs) > 0) {
    by <- .eval(
      "dplyr::join_by(
      deploymentID,
      dplyr::between(timestamp, eventStart, eventEnd)
    )",
      environment()
    )

    .media <- .eval(
      '.d$media |>
      dplyr::full_join(.event_obs, by) |>
      dplyr::rename(sequenceID = "eventID") |>
      dplyr::select(-dplyr::any_of(c("eventStart", "eventEnd"))) |>
      dplyr::relocate(sequenceID, .after = deploymentID)',
      environment()
    )
  } else {
    .media <- .d$media
    if (!"sequenceID" %in% names(.media)) {
      .media$sequenceID <- NA
    }
  }

  if ("filePublic" %in% names(.media)) {
    .media$filePublic <- NULL
  }

  if ("favorite" %in% names(.media)) {
    colnames(.media)[colnames(.media) == "favorite"] <- "favourite"
  }

  if ("mediaComments" %in% names(.media)) {
    colnames(.media)[colnames(.media) == "mediaComments"] <- "comments"
  }

  if (!"_id" %in% names(.media)) {
    .media$`_id` <- NA
  }

  if (!"captureMethod" %in% names(.media)) {
    .media$captureMethod <- NA
  }

  .media <- .eval(
    '.media |>
    dplyr::mutate(
      captureMethod = factor(
        ifelse(
          captureMethod == "activityDetection",
          "motionDetection",
          as.character(captureMethod)
        )
      )
    )',
    environment()
  )

  .media$timestamp <- .parse_cam_datetime(.media$timestamp, tz = tz)

  .d$media <- .media
  rm(.media)

  .d$sequences <- .getSequences(.d$media)

  .d$taxonomy <- .get_Taxonomic_DF(.js$taxonomic)

  if ("order" %in% names(.d$taxonomy)) {
    .d$taxonomy$order[.d$taxonomy$order == ""] <- NA
  }

  if (isTRUE(enrich_taxonomy)) {
    if (.require("taxize")) {
      message(
        "Taxonomy enrichment sends scientific names to GBIF via taxize. ",
        "Use enrich_taxonomy = FALSE to disable these network requests."
      )
      .w <- .getMissingTaxon_GBIF(
        .d$taxonomy$scientificName[!is.na(.d$taxonomy$scientificName)]
      )
      .d$taxonomy <- .fill_missing_taxonomy(.d$taxonomy, .w)
    } else {
      warning(
        "GBIF taxonomy enrichment was requested but 'taxize' is not ",
        "installed; source taxonomy has been retained. Install 'taxize' ",
        "and rerun with update = TRUE to enrich a cached dataset.",
        call. = FALSE
      )
    }
  }

  if ("taxonID" %in% names(.d$observations)) {
    .d$observations$taxonID <- NULL
  }

  .d$observations$taxonID <- dplyr::left_join(
    .d$observations,
    .d$taxonomy,
    by = "scientificName"
  )$taxonID

  list(
    data = .d,
    json = .js,
    directory = normalizePath(.path, winslash = "/", mustWork = FALSE),
    input_files = .input_files,
    source_file_metadata = .source_metadata
  )
}

#--------
setGeneric(
  "camData",
  function(data, habitat, study_area, update, enrich_taxonomy = FALSE, ...,
           overwrite = FALSE) {
    base::standardGeneric("camData")
  }
)

.upgrade_camreport_class <- function(x) {
  has_current_methods <- tryCatch(
    is.function(x$add_report_basemap) && is.function(x$prepare_REM) &&
      "fit" %in% names(formals(x$get_REM)),
    error = function(e) FALSE
  )
  if (isTRUE(has_current_methods)) {
    # Refresh pre-opt-out package methods without discarding seeded caches or
    # replacing user-supplied methods in an otherwise current saved object.
    for (name in c(".get_REM_Param", "fit_REM", "get_REM", "prepare_REM")) {
      method <- get0(name, envir = x, inherits = FALSE)
      if (inherits(method, "refMethodDef") &&
          identical(method@refClassName, "camReport") &&
          !any(grepl(".normalize_rem_seed", deparse(body(method)), fixed = TRUE))) {
        rm(list = name, envir = x)
        do.call("$", list(x, name))
      }
    }
    return(x)
  }

  upgraded <- camR$new()
  fields <- intersect(names(camR$fields()), names(x))
  for (field in fields) {
    upgraded[[field]] <- x[[field]]
  }
  upgraded
}

# Compare whole saved sections, including titles, parent and chunk settings.
# A matching name alone is insufficient evidence that a module is bundled.
.refresh_saved_sections <- function(object, warn = TRUE) {
  if (identical(object$info$report_sections_revision, 2L)) return(invisible(object))
  keys <- c("richness", "co_occurrence")
  read_sections <- function(dir, files) {
    lapply(files, function(file) {
      .read_yml(system.file(dir, paste0(file, ".yml"), package = "camtrapReport",
                            mustWork = TRUE))
    })
  }
  files <- stats::setNames(keys, keys)
  old <- read_sections("compat/sections-v1", files)
  if (isTRUE(object$info$review_legacy_annual_sections)) {
    files <- c(files, population_densities_eow = "pop_densities_EOW",
               model_parameters_eow = "model_parameters_EOW")
  }
  current <- read_sections("reportSections", files)
  state <- new.env(parent = emptyenv())
  state$changed <- character()
  state$review <- character()
  refresh <- function(x) {
    if (inherits(x, ".textSection")) {
      name <- x@name
      if (!name %in% names(current) || identical(x, current[[name]])) return(x)
      if (identical(x, old[[name]])) {
        state$changed <- union(state$changed, name)
        return(current[[name]])
      }
      state$review <- union(state$review, name)
    } else if (is.list(x)) {
      # Preserve names, registry attributes, order and explicit NULL elements.
      x[] <- lapply(x, refresh)
    }
    x
  }
  for (pool in c("Modules", "Status_modules")) {
    modules <- object$reportObjectElements[[pool]]
    if (length(modules)) object$reportObjectElements[[pool]] <- refresh(modules)
  }
  object$reportObjects <- refresh(object$reportObjects)
  object$statusReportObjects <- refresh(object$statusReportObjects)
  if (length(state$changed)) message("Refreshed saved bundled report sections: ", toString(state$changed), ".")
  if (length(state$review) && warn) {
    warning("Retained modified or unrecognized saved report sections: ", toString(state$review),
            ". Check each affected section against the installed definition before ",
            "using its scientific output.", call. = FALSE)
  } else if (!length(state$review)) {
    object$info$report_sections_revision <- 2L
  }
  invisible(object)
}

.upgrade_camreport_analysis <- function(x, warn_sections = TRUE) {
  x <- .upgrade_camreport_class(x)

  defaults <- list(
    rem_parameter_scope = "pooled",
    rem_reps = 10L,
    rem_seed = 42L,
    map_basemap = "openstreetmap"
  )

  if (is.null(x$setting) || !is.list(x$setting)) {
    x$setting <- list()
  }
  for (name in names(defaults)) {
    if (is.null(x$setting[[name]])) {
      x$setting[[name]] <- defaults[[name]]
    }
  }

  if (is.null(x$info$report_sections_revision) ||
      length(x$data$observations$angle) || length(x$rem) || length(x$.rem_params) ||
      length(x$.act_models)) {
    .sync_rem_angle_unit(x)
  }
  current_signature <- .rem_analysis_signature()
  stored_signature <- x$info$rem_analysis_signature
  if (!identical(stored_signature, current_signature)) {
    x$rem <- list()
    x$.rem_params <- list()
    x$.act_models <- list()
    x$.any_data_for_rem <- logical()
    x$info$rem_cache_source <- NULL
    x$info$rem_empty_years <- character()
    x$info$rem_analysis_signature <- current_signature

    # Preserve explicitly configured EOW selections. Older objects may contain
    # authored modules with the same names as the bundled annual modules.
    if (length(x$reportObjectElements$Modules)) {
      x$info$review_legacy_annual_sections <- TRUE
      x$info$report_sections_revision <- NULL
    }
    keep_parameters <- any(vapply(x$reportObjectElements$Profiles, function(profile) {
      inherits(profile, "reportProfile") && "model_parameters_eow" %in% profile@report$module
    }, logical(1)))
    if (!keep_parameters && identical(stored_signature, "rem-v2-annual-scope-individual-count")) {
      # Only this complete former bundled layout identifies the redundant
      # parameter section. A manually attached copy remains a valid choice.
      old_layout <- lapply(c("population_density_annual.yml", "model_parameters_EOW.yml",
                             "pop_densities_EOW.yml"), function(file) {
        .read_yml(system.file("reportSections", file, package = "camtrapReport", mustWork = TRUE))
      })
      refresh_annual <- function(sections) {
        if (!is.list(sections)) return(sections)
        if (identical(unname(sections), old_layout)) {
          message("Refreshed the saved bundled annual density section layout.")
          return(sections[-2L])
        }
        sections[] <- lapply(sections, refresh_annual)
        sections
      }
      x$reportObjects <- refresh_annual(x$reportObjects)
    }
  }

  .refresh_saved_sections(x, warn = warn_sections)
  x
}

#' Read camera-trap data in Camtrap DP format
#'
#' Create a [`camReport`][camReport-classes] object from a Camtrap DP dataset.
#'
#' The function reads the input Camtrap DP dataset and creates a `camReport`
#' object. The resulting object contains processed camera-trap data, metadata,
#' summaries, report text, report modules, and data-status information used to
#' generate automated reports.
#'
#' If habitat information is provided, it is linked to camera locations and
#' used in habitat-related summaries. If a study-area boundary is provided, it
#' is stored with the object and used in spatial summaries where relevant.
#'
#' Imports do not save a cache unless `cache_file` is supplied through `...`.
#' Existing `__camReport_Object.rds` directory caches are still reused unless
#' `update = TRUE`; they are never overwritten implicitly.
#'
#' @param data A character string giving the path to a Camtrap DP dataset,
#'   provided as a ZIP file or an extracted dataset directory.
#' @param habitat An optional data frame containing habitat information for
#'   camera locations. The default is `NULL`.
#' @param study_area An optional study-area boundary provided as a spatial file
#'   path, a `SpatVector`, or an `sf` object. The default is `NULL`.
#' @param update A logical value (default `FALSE`) specifying whether to
#'   recreate a previously saved `camReport` object.
#' @param enrich_taxonomy A single logical value (default `FALSE`) allowing GBIF
#'   taxonomy enrichment when the optional `taxize` package is installed.
#'   Only explicit `TRUE` permits these network requests. This affects fresh
#'   imports; use `update = TRUE` to rebuild a previously cached object.
#' @param ... Named persistence settings: `path` is an existing parent directory
#'   for ZIP extraction (required for ZIP inputs); `cache_file` is an explicit
#'   `.rds` filename for saving or reusing the processed object. Both default to
#'   `NULL`. Other arguments remain reserved. No positional arguments are added.
#' @param overwrite A single logical value (default `FALSE`) allowing a ZIP
#'   input to replace archived files in an existing extraction directory.
#'   Also permits replacing an explicit `cache_file` when rebuilding.
#'   Other files in that directory are retained. This does not control reuse
#'   of a cached object when `data` is already a dataset directory; see
#' `update`.
#'
#' @details
#' Camtrap DP position angles are signed degrees. New imports preserve their
#' values and record `object$setting$rem_angle_unit = "degree"`. When an older
#' saved object lacks a unit declaration, set this field to `"degree"` or
#' `"radian"` after verifying the stored values, or reimport the source data.
#' Changing the unit invalidates cached density results and angle model fits.
#' The first legacy parameter, activity and density caches remain available in
#' `object$info$rem_legacy_calibration` when the upgraded object is saved.
#' On reload, exact historical bundled richness and co-occurrence sections are
#' refreshed in memory. A warning identifies modified sections that need review.
#' Saved profile selections and the original cache file are preserved.
#'
#' `data` currently accepts a file-system path, not an in-memory data frame or
#' list. A dataset directory contains `datapackage.json`, `deployments.csv`,
#' `media.csv`, and `observations.csv`. The following identifiers and columns
#' explain the main relationships; this is not a complete Camtrap DP schema:
#'
#' | File | Contents and important links |
#' | :--- | :--- |
#' | `datapackage.json` | Project metadata and a `taxonomic` list with species names, taxon identifiers, ranks, families, orders, and optional vernacular names. |
#' | `deployments.csv` | One camera deployment per `deploymentID`, with `locationID`, `locationName`, `longitude`, `latitude`, `deploymentStart`, and `deploymentEnd`. |
#' | `media.csv` | Images or videos identified by `mediaID`, linked to `deploymentID`, with `timestamp` and optional capture-method and file metadata. |
#' | `observations.csv` | Species or other classifications linked to `deploymentID`, `mediaID` and/or `eventID`, with `scientificName`, observation level, event times, counts, and optional individual measurements. |
#'
#' A deployment is a period during which a camera is installed at a location.
#' An observation records a classification at media or event level. An event
#' groups related media; camtrapReport uses `sequenceID` internally for this
#' event grouping and derives a `sequences` table from media timestamps. These
#' internal sequences are not an additional input CSV file. See the
#' [Camtrap DP specification](https://camtrap-dp.tdwg.org/) for definitions and
#' the [example-data provenance](https://github.com/spatialecology/camtrapReport/blob/main/inst/external/README-Leuven-dataset.md)
#' for a concrete dataset.
#'
#' Import and [status()] provide package-specific data checks, not formal
#' validation against the complete Camtrap DP schema. Check schema compliance
#' upstream. After correcting source CSV or JSON files, call `camData()` again
#' with `update = TRUE` and the optional inputs, then regenerate [status()].
#' Merely rerunning `status()` on the old object does not reread changed files.
#'
#' @section Files and cache reuse:
#' Folder imports do not write beside the source data. Study areas remain in
#' memory; existing `study_area.map` files are left untouched. ZIP imports require
#' an explicit `path`, extracting into a subdirectory named after the archive.
#' Choose persistent storage when retaining objects across sessions. Existing
#' extraction targets require `overwrite = TRUE`; unrelated files remain and
#' extraction is not transactional. Package installation directories are rejected.
#'
#' Use `camData(data_dir, cache_file = file.path(output_dir, "analysis.rds"))`
#' to save an object explicitly. An existing cache is reused unless `update = TRUE`;
#' rebuilding also requires `overwrite = TRUE`. Study areas are packed into the
#' saved object and restored by `camData(data_dir, cache_file = ...)`. The GUI's
#' Save object action also packs study areas. Keep the source dataset at its
#' recorded location for image access and source freshness checks.
#' Legacy directory caches remain readable when no `cache_file` is supplied.
#' To replace one explicitly, supply its full filename as `cache_file`, together
#' with `update = TRUE, overwrite = TRUE`. Lightweight
#' file-size and modification-time
#' checks warn if the four source CSV/JSON files were changed, added or removed
#' in the dataset root or their recorded directories. The cache is still reused;
#' use `update = TRUE` to rebuild it. Older caches without this metadata also
#' warn because their freshness cannot be verified. No input contents are hashed
#' or reread during this check. Changes that preserve both size and modification
#' time, files in previously unknown nested directories, and changes to optional
#' `habitat` or `study_area` inputs are not detected; rebuild explicitly for
#' these.
#' Only load datasets and saved R objects from sources you trust.
#'
#' ZIP inventories are checked before extraction for unsafe or ambiguous paths
#' and resource limits. The defaults are 100,000 entries (including directories)
#' and 20 GiB of total declared uncompressed size. To adjust these limits, set
#' `options(camtrapReport.max_zip_entries = 100000,
#' camtrapReport.max_zip_bytes = 20 * 1024^3)` before import. Each limit must be
#' a positive finite number. Central-directory Unix/macOS symbolic-link
#' attributes are rejected before extraction; unknown or falsified attribute
#' encodings cannot be reliably identified. Extraction uses R's internal unzip.
#' After extraction, actual file sizes must satisfy the same byte limit and
#' match the inventory before data are read. This is a post-extraction check,
#' not a disk-space bound during decompression: falsified metadata can still
#' cause excessive disk or CPU use before rejection. Compressed archive size
#' and concurrent changes to archives or destination paths are not bounded by
#' these checks. Files already extracted are left in place on failure. These
#' are practical safeguards, not a security sandbox or complete protection
#' against malicious archives.
#'
#' @section Optional taxonomy enrichment:
#' The default `enrich_taxonomy = FALSE` never initiates GBIF taxonomy requests,
#' whether or not `taxize` is installed. With explicit `enrich_taxonomy = TRUE`
#' and `taxize` installed, a fresh import sends scientific names to GBIF to fill
#' missing class and order information. A message announces this network access.
#' Requests can affect import time, privacy and reproducibility. Source-provided
#' names, identifiers and valid classifications are retained; external results
#' fill only missing values after an unambiguous identifier and name match.
#' Existing normalization of taxon-ID URLs to their last path component is
#' unchanged; the original metadata remain available in `object$info$json`.
#' Ambiguous, unmatched or incomplete results remain missing, with a concise
#' warning that does not list the species inventory. Optional lookup failures
#' do not prevent import of the underlying data.
#'
#' No package-level timeout or complete-operation time limit is imposed.
#' The supported `taxize` lookup stages do not offer one consistently verified
#' end-to-end timeout interface; R's global `timeout` option is not a guarantee
#' for these HTTP requests. For predictable offline operation, leave enrichment
#' disabled and supply adequate taxonomy in `datapackage.json`.
#'
#' Without enrichment, imported species names, families, orders and counts are
#' retained, including classes when supplied in the source. Taxonomic classes
#' may otherwise be unavailable. Groups defined by class
#' (for example `wild_mammals`, birds, reptiles or amphibians) may then be
#' absent.
#' Setup reports missing classifications; existing mammal-count summaries can
#' be incomplete and must not be interpreted as ecological absence. Explicit
#' class-based capture requests require available class metadata with a verified
#' match when classification is incomplete; otherwise they stop with a clear
#' error. Partial metadata with verified matches produces a warning.
#' Default
#' order-based groups remain usable when the source supplies the relevant
#' orders. This option does not remove taxonomy already present in a reused
#' cache. Reusing `__camReport_Object.rds` does not query GBIF, even if the
#' enrichment setting changes; use `update = TRUE` to rebuild with that setting.
#' This is a processed-object cache, not a cache of individual GBIF responses.
#' Remote taxonomy can change between fresh lookups. Preserve the source data,
#' processed object and package versions used in analyses.
#'
#' @section Study areas that change over time:
#' `study_area` accepts one boundary per object. Multiple Shiny uploads are
#' the component files of a shapefile (`.shp`, `.shx`, `.dbf`, `.prj`, etc.),
#' not a set of year-specific boundaries. For different survey footprints,
#' prepare separate year-specific datasets and objects with the corresponding
#' boundary, or supply a custom module with an explicit year-to-boundary
#' mapping.
#'
#' @return A [`camReport`][camReport-classes] object.
#'
#' @seealso [report()], [status()], [info()], [gui()]
#' @family camtrapReport data
#'
#' @usage camData(data, habitat, study_area, update, enrich_taxonomy = FALSE,
#'   ..., overwrite = FALSE)
#' @rdname camData
#' @aliases camData
#' @keywords spatial species camera-trap
#'
#' @examples
#' \donttest{
#' # Small import demonstration, not data for ecological inference.
#' # The larger analytical example is in system.file("external", "dataset",
#' # package = "camtrapReport"); see the vignettes for its complete workflow.
#' source_dataset <- system.file(
#'   "external",
#'   "example-small",
#'   package = "camtrapReport"
#' )
#' example_dataset <- tempfile("camtrapReport-example-")
#' dir.create(example_dataset)
#' invisible(file.copy(
#'   list.files(source_dataset, full.names = TRUE),
#'   example_dataset,
#'   recursive = TRUE
#' ))
#'
#' cm <- camData(example_dataset)
#'
#' cm
#'
#' unlink(example_dataset, recursive = TRUE, force = TRUE)
#' }
setMethod(
  "camData",
  signature(data = "character"),
  function(
    data, habitat, study_area = NULL, update = FALSE,
    enrich_taxonomy = FALSE, ..., overwrite = FALSE
  ) {
    if (missing(update)) {
      update <- FALSE
    }
    if (missing(enrich_taxonomy)) {
      enrich_taxonomy <- FALSE
    }
    if (missing(overwrite)) {
      overwrite <- FALSE
    }
    if (!is.logical(enrich_taxonomy) || length(enrich_taxonomy) != 1L ||
        is.na(enrich_taxonomy)) {
      stop("'enrich_taxonomy' must be TRUE or FALSE.", call. = FALSE)
    }
    if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
      stop("'overwrite' must be TRUE or FALSE.", call. = FALSE)
    }

    # Named persistence settings use the existing dots without changing S4
    # formals or positional argument matching.
    extra <- list(...)
    path <- extra[["path"]]
    cache_file <- extra[["cache_file"]]
    if (!is.logical(update) || length(update) != 1L || is.na(update)) {
      stop("'update' must be TRUE or FALSE.", call. = FALSE)
    }
    if (!is.null(path)) {
      if (!is.character(path) || length(path) != 1L || is.na(path) ||
          !nzchar(path)) stop("'path' must be an existing directory.", call. = FALSE)
      path <- path.expand(path)
      .check_output_directory(path)
    }
    if (!is.null(cache_file)) {
      cache_file <- .check_cache_file(cache_file, overwrite = TRUE, read_only = TRUE)
      reuse <- !update && file.exists(cache_file)
      cache_file <- .check_cache_file(cache_file, overwrite = reuse || overwrite,
                                      read_only = reuse)
      if (reuse) {
        cm <- .read_camreport_cache(cache_file)
        source_dir <- if (dir.exists(data)) data else cm$info$directory
        .check_camdata_cache_metadata(cm, source_dir)
        cm <- .upgrade_camreport_analysis(cm)
        if (is.null(cm$reportObjectElements$Profiles)) {
          cm$reportObjectElements$Profiles <- .read_profiles()
        }
        return(cm)
      }
    }

    if (is.null(cache_file) && dir.exists(data) && !update) {
      if ("__camreport_object.rds" %in% tolower(dir(data))) {
        file <- dir(data, full.names = TRUE)
        .w <- grepl("__camReport_Object.rds", file, ignore.case = TRUE)
        if (any(.w)) {
          cm <- .read_camreport_cache(file[.w][1])
          .check_camdata_cache_metadata(cm, data)
          cm <- .upgrade_camreport_analysis(cm)
          if (is.null(cm$reportObjectElements$Profiles)) {
            cm$reportObjectElements$Profiles <- .read_profiles()
          }
          return(cm)
        }
      }
    }

    .camdata_start_time <- Sys.time()
    .camdata_start_message(data)

    if (missing(habitat) || !is.data.frame(habitat)) {
      habitat <- NULL
    }

    if (missing(study_area)) {
      study_area <- NULL
    }

    .d <- .read_camdp(data, path = path, enrich_taxonomy = enrich_taxonomy,
                     overwrite = overwrite)
    .source_metadata <- .d$source_file_metadata

    cm <- camR$new()
    cm <- .upgrade_camreport_analysis(cm)
    cm$setting$locationLegend <- TRUE

    cm$data <- .d$data
    cm$setting$rem_angle_unit <- "degree"
    cm$info$json <- .d$json
    cm$info$directory <- .d$directory

    if (!is.null(habitat)) {
      cm$habitat <- habitat
    }

    if (!is.null(study_area)) {
      if (is.character(study_area)) {
        if (file.exists(study_area)) {
          .v <- try(terra::vect(study_area), silent = TRUE)

          if (inherits(.v, "try-error")) {
            warning("The specified study_area file could not be read.")
          } else {
            cm$study_area$path <- normalizePath(study_area, winslash = "/")
            cm$study_area$object <- .v
            rm(.v)
          }
        } else {
          warning("study_area filename is not available and was ignored.")
        }
      } else if (inherits(study_area, "SpatVector")) {
        cm$study_area$object <- study_area
      } else if (inherits(study_area, "sf")) {
        cm$study_area$object <- terra::vect(study_area)
      } else {
        warning(
          "study_area was ignored; it should be a filename or a spatial object."
        )
      }
    }

    cm$filterExclude <- list(
      scientificName = c(
        "Homo sapiens",
        "Canis lupus familiaris",
        "Felis catus",
        "Ovis aries",
        "Bos taurus",
        "Equus caballus",
        "Capra hircus",
        "Sus scrofa domesticus",
        "Equus africanus asinus",
        "Oryctolagus cuniculus",
        "Camelus dromedarius",
        "Camelus bactrianus",
        "Rangifer tarandus domesticus"
      )
    )

    cm$filterKeep <- list(
      observationType = "animal",
      class = NULL
    )

    cm$add_group(
      "large_mammals",
      list(order = c("Artiodactyla", "Carnivora"))
    )

    cm$filterCount <- 25

    cm$add_group(
      "domestic",
      list(
        scientificName = c(
          "Homo sapiens",
          "Canis lupus familiaris",
          "Felis catus",
          "Ovis aries",
          "Bos taurus",
          "Equus caballus",
          "Capra hircus",
          "Sus scrofa domesticus",
          "Equus africanus asinus",
          "Oryctolagus cuniculus",
          "Camelus dromedarius",
          "Camelus bactrianus",
          "Rangifer tarandus domesticus"
        )
      )
    )

    if (is.null(cm$setting$focus_groups)) {
      cm$setting$focus_groups <- "large_mammals"
    }

    if (!is.null(.d$json$project$title) && .d$json$project$title != "") {
      cm$siteName <- .pretty_label(.d$json$project$title)
    } else {
      cm$siteName <- "Unnamed Site"
    }

    .summarize_spatial(cm)
    .Temporal(cm)
    .Essentials(cm)
    .Annotation(cm)
    .Validation(cm)
    .Species(cm)
    .Visuals_capture_method(cm)

    country <- cm$data_status$Spatial$country
    fg <- .pretty_label(.paste_comma_and(.firstUpper(cm$setting$focus_groups)))
    site_Name <- cm$siteName

    cm$title <- .pretty_label(as.character(glue::glue(
      "Camera-Trap Monitoring Report for {site_Name}, {country}"
    )))

    cm$subtitle <- .pretty_label(
      "Ecological insights from camera-trap data for wildlife monitoring"
    )

    rm(.d)
    gc()

    cm$setup()

    .project_info(cm)
    .get_sampling_text(cm)

    cm$authors <- .get_authors_text(cm)
    cm$institute <- .get_institute(cm)

    cm$description <- paste0(
      "The study was conducted in ",
      cm$siteName,
      ", located in ",
      cm$data_status$Spatial$country,
      ". ",
      "The site is geographically defined by the coordinates ",
      cm$data_status$Spatial$coordinate_range,
      " and covers an area of approximately ",
      cm$data_status$Spatial$MCArea_text,
      ". ",
      cm$reportObjectElements$habitat_text,
      " ",
      cm$reportObjectElements$message,
      " ",
      "The site supports a diverse range of wildlife, with approximately ",
      cm$data_status$Species$Keep_sp_n,
      " species recorded. ",
      "The most frequently observed species include ",
      cm$reportTextElements$most_observed_sp_text,
      "."
    )

    if ("default" %in% profile_names(cm)) {
      .apply_profile(cm, "default", report_type = "report")
      .apply_profile(cm, "default", report_type = "status")
    } else {
      .attach_modules(cm, n = "all")
      .attach_status_modules(cm, n = "all")
    }

    .camdata_done_message(.camdata_start_time, cm$siteName)

    cm$info$source_file_metadata <- .source_metadata
    if (!is.null(cache_file)) {
      .save_camreport_cache(cm, cache_file, overwrite = overwrite)
    }

    cm
  }
)

#--------
