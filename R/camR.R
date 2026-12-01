# Core camReport class and report-generation methods
# Licence: MIT
#--------

.normalize_packages <- function(x) {
  if (is.null(x) || length(x) == 0) {
    return(character())
  }

  x <- as.character(x)
  x <- x[!is.na(x)]

  # split comma-separated entries as well as plain vectors
  x <- unlist(strsplit(x, ",", fixed = TRUE), use.names = FALSE)
  x <- trimws(x)
  x <- x[nzchar(x)]

  unique(x)
}

.rem_analysis_signature <- function() {
  "rem-v3-source-aware-cache"
}

.normalize_rem_scope <- function(x = NULL) {
  if (is.null(x) || length(x) == 0 || is.na(x[1]) || !nzchar(x[1])) {
    x <- "pooled"
  }

  match.arg(tolower(as.character(x)[1]), c("pooled", "annual"))
}

.rem_parameter_key <- function(
  species,
  parameter_scope = "pooled",
  year = NULL,
  reps = 10L,
  seed = 42L
) {
  parameter_scope <- .normalize_rem_scope(parameter_scope)

  if (identical(parameter_scope, "pooled") &&
      identical(as.integer(reps), 10L) && identical(.normalize_rem_seed(seed), 42L)) {
    return(species)
  }

  paste(
    parameter_scope,
    species,
    as.character(year)[1],
    paste0("reps=", as.integer(reps)[1]),
    paste0("seed=", .normalize_rem_seed(seed)),
    sep = "::"
  )
}

.rem_result_key <- function(
  species,
  year = NULL,
  parameter_scope = "pooled",
  reps = 10L,
  seed = 42L
) {
  parameter_scope <- .normalize_rem_scope(parameter_scope)
  result_name <- if (is.null(year)) {
    species
  } else {
    paste0(species, "_", year)
  }

  if (identical(parameter_scope, "pooled") &&
      identical(as.integer(reps), 10L) && identical(.normalize_rem_seed(seed), 42L)) {
    return(result_name)
  }

  paste(
    parameter_scope,
    result_name,
    paste0("reps=", as.integer(reps)[1]),
    paste0("seed=", .normalize_rem_seed(seed)),
    sep = "::"
  )
}

#-----------

.collect_module_packages <- function(x) {
  pkgs_state <- new.env(parent = emptyenv())
  pkgs_state$value <- character()

  add_pkgs <- function(p) {
    if (is.null(p) || length(p) == 0) {
      return()
    }
    if (length(p) == 1 && grepl(",", p, fixed = TRUE)) {
      p <- strsplit(p, ",", fixed = TRUE)[[1]]
    }
    p <- trimws(as.character(p))
    p <- p[nzchar(p)]
    pkgs_state$value <- c(pkgs_state$value, p)
  }

  walk <- function(obj) {
    if (inherits(obj, ".textSection")) {
      if (inherits(obj@Rchunk, ".Rchunk")) {
        add_pkgs(obj@Rchunk@packages)
      } else if (is.list(obj@Rchunk)) {
        for (ch in obj@Rchunk) {
          if (inherits(ch, ".Rchunk")) add_pkgs(ch@packages)
        }
      }
    } else if (is.list(obj)) {
      for (el in obj) {
        walk(el)
      }
    }
  }

  walk(x)
  unique(pkgs_state$value)
}
#-------
#-------
.make_package_loader_chunk <- function(
  pkgs,
  core = "knitr",
  attach_packages = FALSE
) {
  pkgs <- unique(c(.normalize_packages(core), .normalize_packages(pkgs)))

  if (length(pkgs) == 0) {
    return("```{r setup, include=FALSE}\n# no extra packages\n```\n")
  }

  pkg_txt <- toString(sprintf('"%s"', pkgs))

  if (attach_packages) {
    paste0(
      "```{r setup, include=FALSE}\n",
      "pkgs <- c(",
      pkg_txt,
      ")\n",
      "missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, ",
      "logical(1), quietly = TRUE)]\n",
      "if (length(missing_pkgs) > 0) {\n",
      "  stop('Missing package(s): ', paste(missing_pkgs, collapse = ', '),\n",
      "       '. Install them manually or use camtrapReport::install_all(pkgs = missing_pkgs).')\n",
      "}\n",
      "invisible(lapply(pkgs, function(p) {\n",
      "  suppressPackageStartupMessages(library(p, character.only = TRUE))\n",
      "} ))\n",
      "```\n"
    )
  } else {
    paste0(
      "```{r setup, include=FALSE}\n",
      "pkgs <- c(",
      pkg_txt,
      ")\n",
      "missing_pkgs <- pkgs[!vapply(pkgs, requireNamespace, ",
      "logical(1), quietly = TRUE)]\n",
      "if (length(missing_pkgs) > 0) {\n",
      "  stop('Missing package(s): ', paste(missing_pkgs, collapse = ', '),\n",
      "       '. Install them manually or use camtrapReport::install_all(pkgs = missing_pkgs).')\n",
      "}\n",
      "```\n"
    )
  }
}
#---------
#---------
.html_attr_escape <- function(x) {
  x <- as.character(x)[1]
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub('"', "&quot;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  x <- gsub(">", "&gt;", x, fixed = TRUE)
  x
}

.report_logo_block <- function(logo_path = NULL) {
  # 1. User-provided logo
  user_logo <- !is.null(logo_path) &&
    length(logo_path) > 0 &&
    !is.na(logo_path[1]) &&
    nzchar(logo_path[1]) &&
    file.exists(logo_path[1])

  # 2. Default package logo from inst/report-assets
  default_logo <- system.file(
    "report-assets",
    "camtrapReport-logo.png",
    package = "camtrapReport"
  )

  has_default_logo <- nzchar(default_logo) && file.exists(default_logo)

  # 3. Choose which logo to use
  if (isTRUE(user_logo)) {
    final_logo <- normalizePath(logo_path[1], winslash = "/", mustWork = FALSE)
    alt_text <- "Report logo"
  } else if (isTRUE(has_default_logo)) {
    final_logo <- normalizePath(default_logo, winslash = "/", mustWork = FALSE)
    alt_text <- "camtrapReport logo"
  } else {
    final_logo <- NULL
  }

  # 4. Return HTML
  if (!is.null(final_logo)) {
    # Embed the image directly in the HTML report
    img_src <- knitr::image_uri(final_logo)

    paste0(
      "```{=html}\n",
      "<div class=\"report-logo-placeholder\">",
      "<img src=\"",
      .html_attr_escape(img_src),
      "\" alt=\"",
      alt_text,
      "\" />",
      "</div>\n",
      "```\n"
    )
  } else {
    paste0(
      "```{=html}\n",
      "<div class=\"report-logo-placeholder\">",
      "<div class=\"logo-empty\">PNG logo placeholder<br/>200 px wide</div>",
      "</div>\n",
      "```\n"
    )
  }
}

.report_css_block <- function() {
  css_file <- system.file(
    "report-assets",
    "report.css",
    package = "camtrapReport",
    mustWork = TRUE
  )

  css <- paste(
    readLines(
      css_file,
      warn = FALSE,
      encoding = "UTF-8"
    ),
    collapse = "\n"
  )

  paste0(
    "```{=html}\n",
    "<style>\n",
    css,
    "\n</style>\n",
    "<script>\n",
    'document.documentElement.setAttribute("lang", "en");',
    "\n</script>\n",
    "```\n"
  )
}

#---------

# Groups such as large_mammals and wild_mammals can be defined in
# group_definition. Each group can use data columns such as order, class, and
# scientificName. wild_animals can in turn be defined as species outside the
# domestic group.

camR <- setRefClass(
  "camReport",
  fields = list(
    data = "list",
    habitat = "data.frame",
    data_merged = "data.frame",
    study_area = "listORnull",
    siteName = "character",
    title = "character",
    subtitle = "character",
    authors = "character",
    institute = "character",
    logoPath = "character",
    annonator = "character",
    acknowledgement = "character",
    description = "character",
    years = "numeric",
    group_definition = "list",
    filterExclude = "list",
    filterKeep = "list",
    filterCount = "numeric",
    filterDuration = "numeric",
    observed_counts = "data.frame",
    frequent_species = "data.frame",
    camera_stats = "data.frame",
    camera_setup = "data.frame",
    observation_stats = "data.frame",
    species_summary = "list",
    species_stats = "data.frame",
    species_summary_by_habitat = "data.frame",
    capture = "data.frame",
    density_estimates = "data.frame",
    setting = "list",
    sun_times = "data.frameORnull",
    packages = "character",
    info = "list",
    data_status = "list",
    rem = "list",
    .rem_params = "list",
    .act_models = "list",
    # Species names for which REM could not be fitted.
    .any_data_for_rem = 'logical',
    .tempObjects = "list",
    reportTextElements = "list",
    reportObjectElements = "list",
    # .txtSection and .Rchunk objects for the data-status report.
    statusReportObjects = "list",
    reportObjects = "list" # a list of .txtSection and .Rchunk objects
  ),

  methods = list(
    initialize = function() {
      #.loadlib()
      .self$info$report_sections_revision <- 2L

      .self$setting <- list(
        locationLegend = FALSE,
        color = c("#CA6A28", "#6C9100", "#00A383", "#008ADF", "#D44CBF"),
        rem_parameter_scope = "pooled",
        rem_angle_unit = "radian",
        rem_reps = 10L,
        rem_seed = 42L,
        map_basemap = "openstreetmap"
      )

      .self$filterDuration <- 5

      .self$siteName <- "**an unspecified location**"

      .self$description <- paste0(
        "No discription has been provided for this site. The report object ",
        "can be updated by overriding the 'description' field!"
      )

      # A default sampling description was previously assigned here. The field
      # is now populated from the available deployment information.
      .self$title <- 'Report generated using the camtrapReport package'
      .self$authors <- "Monitoring team"
      .self$logoPath <- ''
      #-----
      .self$reportObjectElements$color_palette <- c(
        "#855C75",
        "#D9AF6B",
        "#AF6458",
        "#736F4C",
        "#526A83",
        "#625377",
        "#68855C",
        "#9C9C5E",
        "#A06177",
        "#8C785D",
        "#467378",
        "#7C7C7C",
        "#E58606",
        "#5D69B1",
        "#52BCA3",
        "#99C945",
        "#CC61B0",
        "#24796C",
        "#DAA51B",
        "#2F8AC4",
        "#764E9F",
        "#ED645A",
        "#CC3A8E",
        "#A5AA99",
        "#6D904F",
        "#F6C85F",
        "#B276B2",
        "#DECF3F",
        "#FAA43A",
        "#60BD68",
        "#F15854",
        "#4D4D4D",
        "#B2912F",
        "#7B615C",
        "#1F77B4",
        "#FF7F0E",
        "#2CA02C",
        "#D62728",
        "#9467BD",
        "#8C564B",
        "#E377C2",
        "#17BECF",
        "#0000FF",
        "#FF0000",
        "#00FF00",
        "#000033",
        "#FF00B6",
        "#005300",
        "#FFD300",
        "#009FFF",
        "#9A4D42",
        "#00FFBE",
        "#783FC1",
        "#1F9698",
        "#FFACFD",
        "#B1CC71",
        "#F1085C",
        "#FE8F42",
        "#DD00FF",
        "#201A01",
        "#720055",
        "#766C95",
        "#02AD24",
        "#C8FF00",
        "#886C00",
        "#FFB79F",
        "#858567",
        "#A10300",
        "#14F9FF",
        "#00479E",
        "#DC5E93",
        "#93D4FF",
        "#004CFF"
      )

      .self$reportObjectElements$richness_palette <- c(
        "#2D8B3F",
        "#91FF00",
        "#FFDA00",
        "#FF9100",
        "#FF4800",
        "#FF0000",
        "#D33682",
        "#7F00FF",
        "#00CED1",
        "#FFA07A",
        "#1E90FF",
        "#8B4513",
        "#808000",
        "#FF69B4",
        "#00FA9A",
        "#A52A2A",
        "#9370DB",
        "#4682B4",
        "#FF1493",
        "#20B2AA"
      )

      .self$reportObjectElements$acadia_colors <- c(
        "#855C75",
        "#D9AF6B",
        "#AF6458",
        "#736F4C",
        "#526A83",
        "#625377",
        "#68855C",
        "#9C9C5E",
        "#A06177",
        "#8C785D",
        "#467378",
        "#7C7C7C"
      )
      .self$.tempObjects$fig.n <- 1
      .self$.tempObjects$tab.n <- 1
    },
    add_group = function(name, x) {
      # add the group to group_definition
      # x should be a named list
      if (!is.list(x)) {
        stop('x should be a named list...!')
      }

      if (
        !any(
          c('order', 'class', 'scientificName', 'observationType') %in% names(x)
        )
      ) {
        stop(
          'Currently, only items from c("order","class",',
          '"scientificName","observationType") are allowed to define a group!'
        )
      }

      .self$group_definition[[name]] <- x
    },
    get_group = function(name) {
      .self$group_definition[[name]]
    },
    set_focus_group = function(x) {
      if (length(.self$species_summary) > 0) {
        x <- x[x %in% .self$species_summary$count$Group]
        if (length(x) > 0) {
          .self$setting$focus_groups <- x
        } else {
          stop(
            'the specified groups are not defined (or there is no match)...!'
          )
        }
      } else {
        if (length(names(.self$group_definition)) > 0) {
          x <- x[x %in% names(.self$group_definition)]
          if (length(x) > 0) {
            .self$setting$focus_groups <- x
          } else {
            stop(
              'the specified groups are not defined (or there is no match)...!'
            )
          }
        }
      }
    },
    get_focus_group = function(sp) {
      # identify the focus group of a species:
      .n <- names(.self$species_summary)
      if (length(.n) > 0) {
        .n <- .n[.n != 'count']
        if (length(sp) > 1) {
          .o <- NULL
          for (.s in sp) {
            for (.g in .n) {
              if (.s %in% get_speciesNames(.g)) {
                .o <- c(.o, .g)
                break
              }
            }
          }
          names(.o) <- sp
          return(.o)
        } else {
          for (.g in .n) {
            if (sp %in% get_speciesNames(.g)) {
              return(.g)
            }
          }
        }
      } else {
        stop('No species summay information...run "setup" first...')
      }
    },
    get_speciesNames = function(group = NULL, all = FALSE) {
      # if all = T -> all species (without accounting for filtering is returned)
      if (all) {
        return(unique(.self$data$observations$scientificName))
      }
      #-------------------------------
      if (length(.self$species_summary) == 0) {
        stop('No species summay information...run "setup" first...')
      }
      #----
      if (is.null(group)) {
        unique(unlist(lapply(.self$species_summary, function(x) {
          x$site_list$scientificName
        })))
      } else if (is.character(group)) {
        if (length(group) == 1) {
          if (group %in% names(.self$species_summary)) {
            unique(.self$species_summary[[group]]$site_list$scientificName)
          } else {
            if (group %in% .self$species_summary$count$Name) {
              .g <- .self$species_summary$count$Group[
                .self$species_summary$count$Name == group
              ]
              unique(.self$species_summary[[.g]]$site_list$scientificName)
            } else if (group %in% names(.self$group_definition)) {
              # A defined group can have no species above the current threshold.
              character()
            } else {
              stop('group is unknown!')
            }
          }
        } else {
          .n <- NULL
          for (.g in group) {
            if (.g %in% names(.self$species_summary)) {
              .n <- c(
                .n,
                unique(.self$species_summary[[.g]]$site_list$scientificName)
              )
            } else {
              if (.g %in% .self$species_summary$count$Name) {
                .gg <- .self$species_summary$count$Group[
                  .self$species_summary$count$Name == .g
                ]
                .n <- c(
                  .n,
                  unique(.self$species_summary[[.gg]]$site_list$scientificName)
                )
              }
            }
          }
          if (length(.n) > 0) {
            .n
          } else {
            stop('group is unknown!')
          }
        }
      } else {
        stop('group is unknown!')
      }
    },
    getFigureNumber = function(text = TRUE) {
      # if text if FALSE, only number is returned!
      .n <- .self$.tempObjects$fig.n
      .self$.tempObjects$fig.n <- .n + 1
      if (text) {
        paste0('**Figure.', .n, '**:')
      } else {
        .n
      }
    },
    getTableNumber = function(text = TRUE) {
      .n <- .self$.tempObjects$tab.n
      .self$.tempObjects$tab.n <- .n + 1
      if (text) {
        paste0('**Table ', .n, '**:')
      } else {
        .n
      }
    },
    recetFigTabNumber = function() {
      .self$.tempObjects$fig.n <- .self$.tempObjects$tab.n <- 1
    },
    richness = function(year = NULL, spList = NULL) {
      # if year is NULL -> total
      # spList can hold scientific names, for example from a focus group. A
      # NULL value selects all species.

      .d <- .self$data$observations |>
        dplyr::filter(!is.na(scientificName)) |>
        dplyr::left_join(.self$data$deployments, by = 'deploymentID') |>
        dplyr::mutate(year = .getYear(timestamp)) |>
        dplyr::select(scientificName, locationID, year)

      if (!is.null(spList)) {
        .d <- .d[.d$scientificName %in% spList, ]
      }
      #------
      if (is.null(year)) {
        .rich <- .d |>
          dplyr::group_by(locationID) |>
          dplyr::summarise(
            Richness = length(unique(scientificName)),
            Species_List = toString(sort(unique(scientificName))),
            Community_Composition = toString(
              paste0(
                paste0(sort(unique(scientificName)), " ("),
                paste0(
                  table(scientificName)[sort(unique(scientificName))],
                  ")"
                )
              )
            ),
            .groups = "drop"
          ) |>
          dplyr::left_join(.self$data$locations, by = 'locationID')
      } else {
        year <- year[year %in% .self$years]
        if (length(year) > 0) {
          .d <- .d[.d$year %in% year, ]
          .rich <- .d |>
            dplyr::group_by(locationID, year) |>
            dplyr::summarise(
              Richness = length(unique(scientificName)),
              Species_List = toString(sort(unique(scientificName))),
              Community_Composition = toString(
                paste0(
                  paste0(sort(unique(scientificName)), " ("),
                  paste0(
                    table(scientificName)[sort(unique(scientificName))],
                    ")"
                  )
                )
              ),
              .groups = "drop"
            ) |>
            dplyr::left_join(.self$data$locations, by = 'locationID')
        } else {
          stop('No records are available for the specified years...!')
        }
      }
      # Preserve the existing observation-year summaries and add genuine
      # nondetections only where a deployment documents positive sampling time.
      if (is.null(spList) || length(spList) > 0L) {
        .calc_effort(.self$data) # Validate join keys before constructing the frame.
        .dep <- .self$data$deployments
        .start <- .dep$deploymentStart
        .end <- .dep$deploymentEnd
        .valid <- is.finite(as.numeric(.start)) &
          is.finite(as.numeric(.end)) & .end > .start
        if (is.null(year)) {
          .frame <- unique(.dep[.valid, "locationID", drop = FALSE])
          .keys <- "locationID"
        } else {
          .tz <- attr(.self$data$observations$timestamp, "tzone")
          if (is.null(.tz) || !nzchar(.tz[1L])) .tz <- "UTC"
          .frame <- do.call(rbind, lapply(unique(year), function(.yr) {
            .lower <- as.POSIXct(paste0(.yr, "-01-01"), tz = .tz[1L])
            .upper <- as.POSIXct(paste0(.yr + 1, "-01-01"), tz = .tz[1L])
            .active <- .valid & .start < .upper & .end > .lower
            .rows <- unique(.dep[.active, "locationID", drop = FALSE])
            .rows$year <- rep(.yr, nrow(.rows))
            .rows
          }))
          .keys <- c("locationID", "year")
        }
        .missing <- dplyr::anti_join(.frame, .rich, by = .keys)
        if (nrow(.missing) > 0L) {
          .missing$Richness <- 0L
          .missing$Species_List <- ""
          .missing$Community_Composition <- ""
          .missing <- dplyr::left_join(.missing, .self$data$locations,
                                      by = "locationID")
          .rich <- dplyr::bind_rows(.rich, .missing[, names(.rich)])
        }
      }
      .rich
    },
    spatial_density = function(
      x = NULL,
      species = NULL,
      year = NULL,
      .crs = NULL,
      .ext = NULL,
      .crop = NULL
    ) {
      # spatial density raster map
      # x: the output of species_summary_by_location wit cor_matrix=F
      # If x is NULL, species_summary_by_location() is called with the other
      # arguments.
      # .crop: projected study_area used to crop the density map
      #---------

      if (!requireNamespace("spatstat", quietly = TRUE)) {
        stop(
          "Package 'spatstat' is required for spatial density. ",
          "Install it with install.packages('spatstat') and retry.",
          call. = FALSE
        )
      }

      if (is.null(x)) {
        x <- .self$species_summary_by_location(
          year = year,
          spList = species,
          cor_matrix = FALSE
        )
        x$lon <- x$longitude
        x$lat <- x$latitude
        x <- vect(x, geom = c('lon', 'lat'), crs = crs(rast()))
        x <- .get_projected_vect(x)
        .crs <- crs(x)
        x <- as.data.frame(x, geom = "XY")
      }

      xr <- range(x$x, na.rm = TRUE)
      yr <- range(x$y, na.rm = TRUE)

      if (!is.null(.ext) && length(as.vector(.ext)) == 4) {
        .ext <- as.vector(.ext)
        if (!is.null(.crop)) {
          if (
            xr[1] < .ext[1] ||
              xr[2] > .ext[2] ||
              yr[1] < .ext[3] ||
              yr[2] > .ext[4]
          ) {
            .ww <- NULL
            .w <- xr[1] - .ext[1]
            if (.w < 0) {
              .ww <- c(.ww, abs(.w))
            }
            .w <- xr[2] - .ext[2]
            if (.w > 0) {
              .ww <- c(.ww, .w)
            }
            .w <- yr[1] - .ext[1]
            if (.w < 0) {
              .ww <- c(.ww, abs(.w))
            }
            .w <- yr[2] - .ext[2]
            if (.w > 0) {
              .ww <- c(.ww, .w)
            }
            .ww <- max(.ww)
            .ww <- .ww + (.ww * 0.1)
            .crop <- terra::buffer(.crop, .ww)
          }
        }

        xr[1] <- min(c(.ext[1], xr[1]))
        xr[2] <- max(c(.ext[2], xr[2]))
        yr[1] <- min(c(.ext[3], yr[1]))
        yr[2] <- max(c(.ext[4], yr[2]))
      }
      # if (!is.null(.self$study_area) && !is.null(.self$study_area$path)) {
      #   .self$study_area$object <- terra::readRDS(.self$study_area$path)
      #   if (exists(".crs") && !is.null(.crs)) {
      #     .crop <- project(.self$study_area$object,.crs)
      #     .ext <- as.vector(ext(.crop))
      #   } else {
      #     if (.is.projected(.self$study_area$object)) {
      #       .crop <- .get_projected_vect(
      #         project(.self$study_area$object, crs(rast()))
      #       )
      #       .crs <- crs(.crop)
      #       .ext <- as.vector(ext(.crop))
      #     } else {
      #       .crop <- .get_projected_vect(.self$study_area$object)
      #       .crs <- crs(.crop)
      #       .ext <- as.vector(ext(.crop))
      #     }
      #   }
      #
      #   xr[1] <- min(c(.ext[1],xr[1]))
      #   xr[2] <- max(c(.ext[2],xr[2]))
      #   yr[1] <- min(c(.ext[3],yr[1]))
      #   yr[2] <- max(c(.ext[4],yr[2]))
      # }
      #-----

      .w <- (xr[2] - xr[1]) * 0.1
      xr[1] <- xr[1] - .w
      xr[2] <- xr[2] + .w

      .w <- (yr[2] - yr[1]) * 0.1
      yr[1] <- yr[1] - .w
      yr[2] <- yr[2] + .w
      #------
      .win <- .eval(
        "spatstat.geom::owin(xrange = xr, yrange = yr)",
        env = environment()
      )
      .ppp_obj <- .eval(
        paste0(
          "spatstat.geom::ppp(x = x$x, y=x$y,window= .win,",
          "marks=x$total_observations)"
        ),
        env = environment()
      )
      den <- density(.ppp_obj, weights = x$total_observations)
      den$v <- den$v / max(den$v, na.rm = TRUE)
      r <- rast(den)
      terra::crs(r) <- .crs
      names(r) <- 'spatial_density'
      #----
      if (!is.null(.crop)) {
        r <- terra::crop(r, .crop, mask = TRUE)
      }
      r
    },
    species_summary_by_location = function(
      year = NULL,
      spList = NULL,
      cor_matrix = TRUE,
      PA = TRUE
    ) {
      # cor_matrix = TRUE returns the correlation of the co-occurrence matrix
      # across locations. Otherwise, a species summary is returned. PA = TRUE
      # uses presence/absence; FALSE uses counts.
      #-----------------------
      if (is.null(spList)) {
        .d <- .self$data$observations |>
          dplyr::filter(
            !is.na(scientificName),
            scientificName != "",
            grepl("\\s", scientificName)
          ) |>
          dplyr::left_join(.self$data$deployments, by = 'deploymentID') |>
          dplyr::mutate(Year = .getYear(timestamp))
      } else {
        .d <- .self$data$observations |>
          dplyr::filter(scientificName %in% spList) |>
          dplyr::left_join(.self$data$deployments, by = 'deploymentID') |>
          dplyr::mutate(Year = .getYear(timestamp))
      }
      #----
      if (!is.null(.self$observed_counts$scientificName)) {
        .d <- .d |>
          dplyr::filter(
            scientificName %in% .self$observed_counts$scientificName
          )
      }
      #----
      if (!is.null(year)) {
        year <- year[year %in% .self$years]
        if (length(year) > 0) {
          .d <- .d |>
            dplyr::filter(Year %in% year)
        } else {
          stop('No records are available for the specified years...!')
        }
      }
      #-------
      if (nrow(.d) > 0) {
        .d <- .d |>
          dplyr::group_by(locationID, scientificName) |>
          dplyr::summarise(
            total_observations = dplyr::n_distinct(observationID),
            total_count = sum(count, na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::left_join(
            .self$data$locations,
            by = "locationID",
            multiple = "any"
          )

        #----
        if (cor_matrix) {
          if (PA) {
            .d <- .d |>
              dplyr::group_by(locationID, scientificName) |>
              dplyr::summarise(count = dplyr::n(), .groups = "drop") |>
              .pivot_wider(
                names_from = scientificName,
                values_from = count,
                fill = 0
              )

            sp_mat <- as.matrix(.d[, -1])
            rownames(sp_mat) <- .d$locationID

            sp_mat <- sp_mat[, colSums(sp_mat) > 1, drop = FALSE]

            if (ncol(sp_mat) > 1) cor(sp_mat, use = "pairwise.complete.obs")
          } else {
            .d <- .d |>
              dplyr::group_by(locationID, scientificName) |>
              dplyr::summarise(count = total_count, .groups = "drop") |>
              .pivot_wider(
                names_from = scientificName,
                values_from = count,
                fill = 0
              )

            sp_mat <- as.matrix(.d[, -1])
            rownames(sp_mat) <- .d$locationID

            sp_mat <- sp_mat[, colSums(sp_mat) > 1, drop = FALSE]

            if (ncol(sp_mat) > 1) {
              cor(sp_mat, use = "pairwise.complete.obs", method = 'spearman')
            }
          }
        } else {
          .d
        }
      }
    },
    .get_REM_Param = function(
      sp,
      activity_only = FALSE,
      parameter_scope = "pooled",
      year = NULL,
      data = NULL,
      reps = 10L,
      seed = 42L
    ) {
      parameter_scope <- .normalize_rem_scope(parameter_scope)
      reps <- as.integer(reps)[1]
      seed <- .normalize_rem_seed(seed)
      .validate_rem_settings(reps, seed)
      .sync_rem_cache(.self)
      analysis_data <- if (!is.null(data)) {
        data
      } else if (identical(parameter_scope, "annual") && !is.null(year)) {
        .self$get_data_subset(year)
      } else {
        .self$data
      }
      # Explicit noncanonical subsets must not read or replace object caches.
      cacheable <- is.null(data) || identical(
        .rem_source(analysis_data),
        .rem_source(if (identical(parameter_scope, "annual") && !is.null(year)) {
          .self$get_data_subset(year)
        } else .self$data)
      )
      cache_key <- .rem_parameter_key(
        sp,
        parameter_scope = parameter_scope,
        year = year,
        reps = reps,
        seed = seed
      )

      declared_unit <- attr(analysis_data, "rem_angle_unit", exact = TRUE) %||%
        attr(analysis_data$observations, "rem_angle_unit", exact = TRUE)
      angle_unit <- declared_unit %||% if (cacheable) .self$setting$rem_angle_unit
      if (!is.null(declared_unit) && !identical(declared_unit, .self$setting$rem_angle_unit)) {
        cacheable <- FALSE
      }
      if (activity_only) {
        if (cacheable && is.list(.self$.rem_params[[cache_key]])) {
          return(.self$.rem_params[[cache_key]])
        }

        if (
          !cacheable || is.null(.self$.act_models[[cache_key]]) ||
            !is.list(.self$.act_models[[cache_key]])
        ) {
          if (!.require("activity")) {
            warning(
              'The "activity" package is not installed; it is required ',
              "for REM activity-model estimation. ",
              "Install it with install.packages('activity') and retry.",
              call. = FALSE
            )
            return(NULL)
          }

          x <- try(
            .with_preserved_seed(seed, {
              deployment_locations <- analysis_data$deployments |>
                dplyr::left_join(analysis_data$locations, by = "locationID")
              dat <- analysis_data$observations |>
                dplyr::left_join(deployment_locations, by = "deploymentID")
              activity_model <- .fit_actmodel(dat, species = sp, reps = reps)

              list(activity_model = activity_model)
            }),
            silent = TRUE
          )

          if (!inherits(x, "try-error")) {
            if (cacheable) .self$.act_models[[cache_key]] <- x
            return(x)
          }
        } else {
          return(.self$.act_models[[cache_key]])
        }

        return(NULL)
      }

      angle_unit <- .require_rem_angle_unit(angle_unit)
      if (cacheable && is.list(.self$.rem_params[[cache_key]])) {
        return(.self$.rem_params[[cache_key]])
      }

      if (!.require("camtrapDensity")) {
        warning(
          'The "camtrapDensity" package is not installed; it is required ',
          "for REM parameter estimation. ",
          "Install it from https://camera-traps.r-universe.dev and retry.",
          call. = FALSE
        )
        return(NULL)
      }

        if (!.require("activity")) {
          warning(
            'The "activity" package is not installed; it is required ',
            "for REM activity-model estimation. ",
            "Install it with install.packages('activity') and retry.",
            call. = FALSE
          )
          return(NULL)
        }

      x <- try(
        .with_preserved_seed(seed, {
          radius_model <- .fit_detmodel(
            radius ~ 1,
            analysis_data$observations,
            species = sp,
            truncation = "5%",
            quiet = TRUE
          )
          angle_model <- .fit_detmodel(
            angle ~ 1,
            analysis_data$observations,
            species = sp,
            unit = angle_unit,
            quiet = TRUE
          )
          speed_model <- .fit_speedmodel(
            analysis_data$observations,
            species = sp,
            reps = reps
          )

          deployment_locations <- analysis_data$deployments |>
            dplyr::left_join(analysis_data$locations, by = "locationID")
          dat <- analysis_data$observations |>
            dplyr::left_join(deployment_locations, by = "deploymentID")
          activity_model <- .fit_actmodel(dat, species = sp, reps = reps)

          list(
            radius_model = radius_model,
            angle_model = angle_model,
            speed_model = speed_model,
            activity_model = activity_model
          )
        }),
        silent = TRUE
      )

      if (!inherits(x, "try-error")) {
        if (cacheable) .self$.rem_params[[cache_key]] <- x
        return(x)
      }

      NULL
    },
    fit_REM = function(
      sp,
      parameter_scope = NULL,
      reps = NULL,
      seed = NULL
    ) {
      if (is.null(parameter_scope)) {
        parameter_scope <- .self$setting$rem_parameter_scope
      }
      parameter_scope <- .normalize_rem_scope(parameter_scope)

      if (is.null(reps)) {
        reps <- .self$setting$rem_reps
      }
      if (is.null(seed)) {
        seed <- .self$setting$rem_seed
      }
      reps <- as.integer(reps)[1]
      seed <- .normalize_rem_seed(seed)
      .sync_rem_cache(.self)

      if (!is.finite(reps) || reps < 1L) {
        stop("'reps' must be a positive integer.")
      }
      if (!identical(seed, "none") && !is.finite(seed)) {
        stop("'seed' must be a finite integer.")
      }

      .require_rem_angle_unit(.self$setting$rem_angle_unit)
      .g <- .self$get_focus_group(sp)
      if (!.g %in% names(.self$rem)) {
        .self$rem[[.g]] <- list()
      }

      .make_result <- function(dat, species_params, year) {
        trdat <- .get_traprate_data(dat, species = sp)
        .parameters <- .get_parameter_table(
          trdat,
          radius_model = species_params$radius_model,
          angle_model = species_params$angle_model,
          speed_model = species_params$speed_model,
          activity_model = species_params$activity_model,
          reps = reps,
          seed = seed
        )
        .density_estimates <- .rem(.parameters)
        .density_estimates <- .eval(
          paste0(
            "camtrapDensity::convert_units(.density_estimates, ",
            "radius_unit = \"m\", angle_unit = \"degree\", ",
            "active_speed_unit = \"km/hour\", ",
            "overall_speed_unit = \"km/day\")"
          ),
          environment()
        )

        if ("vernacularNames.eng" %in% colnames(dat$taxonomy)) {
          english_name <- dat$taxonomy$vernacularNames.eng[
            dat$taxonomy$scientificName == sp
          ]
        } else if ("vernacularNames" %in% colnames(dat$taxonomy)) {
          english_name <- dat$taxonomy$vernacularNames[
            dat$taxonomy$scientificName == sp
          ]
        } else {
          english_name <- "Unknown"
        }
        english_name <- unique(english_name[!is.na(english_name)])
        if (length(english_name) == 0) {
          english_name <- "Unknown"
        }

        data.frame(
          scientificName = sp,
          EnglishName = english_name[1],
          Year = year,
          Metric = rownames(.density_estimates),
          parameterScope = parameter_scope,
          countUnit = "individuals",
          remReps = reps,
          remSeed = if (identical(seed, "none")) NA_integer_ else seed,
          .density_estimates,
          row.names = NULL
        )
      }

      .density_estimate_list <- list()

      for (year in .self$years) {
        result_key <- .rem_result_key(sp, year, parameter_scope, reps, seed)
        if (identical(parameter_scope, "annual") &&
            .rem_cached(.self$rem[[.g]][[result_key]]) &&
            .rem_year_eligible(.self, sp, year)) {
          .density_estimate_list[[result_key]] <- .self$rem[[.g]][[result_key]]
          next
        }
        dat <- .self$get_data_subset(year = year)
        if (nrow(dat$observations) == 0) {
          if (!as.character(year) %in% .self$info$rem_empty_years) {
            message("Skipping REM for year ", year,
                    ": deployments are present but there are no observations.")
          }
          .self$info$rem_empty_years <- unique(c(
            .self$info$rem_empty_years, as.character(year)
          ))
          next
        }

        if (identical(parameter_scope, "annual") &&
            !any(.any_data_for_rem(dat, sp, .self$setting$rem_angle_unit) %in% TRUE)) {
          .self$rem[[.g]][[result_key]] <- NULL
          message("Skipping annual REM for ", sp, " in ", year,
                  ": the species-year does not meet the existing REM input requirements.")
          next
        }

        parameter_data <- if (identical(parameter_scope, "annual")) {
          dat
        } else {
          .self$data
        }
        parameter_year <- if (identical(parameter_scope, "annual")) {
          year
        } else {
          NULL
        }

        species_params <- .self$.get_REM_Param(
          sp,
          parameter_scope = parameter_scope,
          year = parameter_year,
          data = parameter_data,
          reps = reps,
          seed = seed
        )

        if (is.null(species_params)) {
          next
        }

        x <- .try_rem_result(.make_result(dat, species_params, year))
        if (!is.null(x)) {
          result_key <- .rem_result_key(
            sp,
            year = year,
            parameter_scope = parameter_scope,
            reps = reps,
            seed = seed
          )
          .density_estimate_list[[result_key]] <- x
        }
      }

      if (length(.density_estimate_list) > 0) {
        for (n in names(.density_estimate_list)) {
          .self$rem[[.g]][[n]] <- .density_estimate_list[[n]]
        }

        if (identical(parameter_scope, "pooled")) {
          dat <- .self$data
          species_params <- .self$.get_REM_Param(
            sp,
            parameter_scope = parameter_scope,
            data = dat,
            reps = reps,
            seed = seed
          )

          if (!is.null(species_params) && nrow(dat$observations) > 0) {
            x <- .try_rem_result(.make_result(dat, species_params, 9999))
            if (!is.null(x)) {
              total_key <- .rem_result_key(
                sp,
                parameter_scope = parameter_scope,
                reps = reps,
                seed = seed
              )
              .self$rem[[.g]][[total_key]] <- x
            }
          }
        }

        return(invisible(TRUE))
      }

      if (length(.self$.any_data_for_rem) == 0) {
        .self$.any_data_for_rem <- .any_data_for_rem(.self$data, angle_unit = .self$setting$rem_angle_unit)
      } else if (!identical(parameter_scope, "annual")) {
        .self$.any_data_for_rem[sp] <- FALSE
      }

      invisible(FALSE)
    },
    get_REM = function(
      .sp,
      parameter_scope = NULL,
      reps = NULL,
      seed = NULL,
      fit = TRUE
    ) {
      if (length(.sp) > 1) {
        stop(
          "length(.sp) > 1; a single species name should be provided ",
          "to get_REM!"
        )
      }

      if (is.null(parameter_scope)) {
        parameter_scope <- .self$setting$rem_parameter_scope
      }
      parameter_scope <- .normalize_rem_scope(parameter_scope)
      if (is.null(reps)) {
        reps <- .self$setting$rem_reps
      }
      if (is.null(seed)) {
        seed <- .self$setting$rem_seed
      }
      reps <- as.integer(reps)[1]
      seed <- .normalize_rem_seed(seed)
      .validate_rem_settings(reps, seed)
      .sync_rem_cache(.self)

      if (identical(.self$setting$rem_angle_unit, "unknown")) {
        if (isTRUE(fit)) .require_rem_angle_unit(.self$setting$rem_angle_unit)
        return(NULL)
      }
      if (identical(parameter_scope, "annual") ||
          length(.self$.any_data_for_rem) == 0) {
        .self$.any_data_for_rem <- .any_data_for_rem(.self$data, angle_unit = .self$setting$rem_angle_unit)
      } else if (!.sp %in% names(.self$.any_data_for_rem)) {
        .self$.any_data_for_rem <- .any_data_for_rem(.self$data, angle_unit = .self$setting$rem_angle_unit)
      }

      has_rem_data <- length(.self$.any_data_for_rem) > 0 &&
        .sp %in% names(.self$.any_data_for_rem) &&
        isTRUE(.self$.any_data_for_rem[[.sp]])

      if (!has_rem_data && isTRUE(fit)) {
        if (identical(parameter_scope, "annual")) {
          return(NULL)
        }
        .tmp <- .self$.get_REM_Param(
          .sp,
          activity_only = TRUE,
          reps = reps,
          seed = seed
        )
        return(NULL)
      }

      .g <- .self$get_focus_group(.sp)
      result_years <- .self$years
      if (identical(parameter_scope, "annual")) {
        result_years <- result_years[vapply(result_years, function(year) {
          .rem_year_eligible(.self, .sp, year)
        }, logical(1))]
      }
      storage_names <- vapply(
        result_years,
        function(year) {
          .rem_result_key(
            .sp,
            year = year,
            parameter_scope = parameter_scope,
            reps = reps,
            seed = seed
          )
        },
        character(1)
      )
      display_names <- paste0(.sp, "_", result_years)

      if (identical(parameter_scope, "pooled")) {
        storage_names <- c(
          storage_names,
          .rem_result_key(
            .sp,
            parameter_scope = parameter_scope,
            reps = reps,
            seed = seed
          )
        )
        display_names <- c(display_names, .sp)
      }

      available <- character()
      if (.g %in% names(.self$rem)) {
        available <- names(.self$rem[[.g]])
      }

      needs_fit <- if (identical(parameter_scope, "annual")) {
        length(.rem_missing_years(.self, .sp, reps, seed)) > 0L
      } else {
        !any(storage_names %in% available)
      }
      if (isTRUE(fit) && needs_fit) {
        fit_ok <- .self$fit_REM(
          .sp,
          parameter_scope = parameter_scope,
          reps = reps,
          seed = seed
        )
        if (!isTRUE(fit_ok)) {
          return(NULL)
        }
        available <- names(.self$rem[[.g]])
      }

      keep <- storage_names %in% available
      if (!any(keep)) {
        return(NULL)
      }

      out <- .self$rem[[.g]][storage_names[keep]]
      names(out) <- display_names[keep]
      out
    },
    prepare_REM = function(sp = NULL, reps = NULL, seed = NULL) {
      "Prepare independent annual REM estimates for EOW before rendering."
      settings <- .eow_rem_settings(.self)
      if (is.null(reps)) reps <- settings$reps
      if (is.null(seed)) seed <- settings$seed
      reps <- as.integer(reps)[1]
      seed <- .normalize_rem_seed(seed)
      .validate_rem_settings(reps, seed)
      .sync_rem_cache(.self)
      if (is.null(sp)) {
        sp <- .self$get_speciesNames(.self$setting$focus_groups)
      }
      sp <- unique(as.character(sp))
      sp <- sp[!is.na(sp) & nzchar(sp)]
      eligible <- .any_data_for_rem(.self$data, angle_unit = .self$setting$rem_angle_unit)
      sp <- sp[sp %in% names(eligible)[!is.na(eligible) & eligible]]
      announced <- FALSE
      for (species in sp) {
        if (!length(.rem_missing_years(.self, species, reps, seed))) next
        if (!announced) {
          message(
            "[camtrapReport] Calculating annual REM estimates for the EOW profile.\n",
            "[camtrapReport] Models are fitted separately for each species and year.\n",
            "[camtrapReport] This step may take several minutes."
          )
          announced <- TRUE
        }
        .self$get_REM(species, parameter_scope = "annual", reps = reps, seed = seed)
        missing_years <- .rem_missing_years(.self, species, reps, seed)
        if (length(missing_years)) {
          warning("Annual REM estimates unavailable for ", species, " in ",
                  toString(missing_years), ". These fits will be retried on the next preparation.",
                  call. = FALSE)
        }
      }
      invisible(.self)
    },
    add_report_basemap = function(
      map,
      bounds,
      group = "Background",
      mode = NULL
    ) {
      if (is.null(mode) || length(mode) == 0) {
        mode <- .self$setting$map_basemap
      }
      if (is.null(mode) || length(mode) == 0 || is.na(mode[1])) {
        mode <- "openstreetmap"
      }
      mode <- tolower(as.character(mode)[1])
      mode <- match.arg(
        mode,
        c("offline", "cartodb", "esri", "openstreetmap")
      )

      bounds <- as.numeric(bounds)
      if (length(bounds) != 4 || !all(is.finite(bounds))) {
        stop("'bounds' must contain finite lng1, lat1, lng2, and lat2 values.")
      }

      lng_range <- sort(bounds[c(1, 3)])
      lat_range <- sort(bounds[c(2, 4)])
      lng_pad <- max(diff(lng_range) * 0.08, 0.002)
      lat_pad <- max(diff(lat_range) * 0.08, 0.002)
      lng_range <- lng_range + c(-lng_pad, lng_pad)
      lat_range <- lat_range + c(-lat_pad, lat_pad)

      # Keep a self-contained background below tiles and ecological overlays.
      # Failed remote layers can then be removed without leaving a grey map.
      offline_pane <- "camtrap-report-background"
      map <- .eval(
        "leaflet::addMapPane(map, offline_pane, zIndex = 190)",
        environment()
      )
      map <- .eval(
        paste0(
          "leaflet::addRectangles(map, ",
          "lng1 = lng_range[1], lat1 = lat_range[1], ",
          "lng2 = lng_range[2], lat2 = lat_range[2], ",
          "stroke = FALSE, fillColor = '#F2F1EC', ",
          "fillOpacity = 1, group = group, ",
          "options = leaflet::pathOptions(interactive = FALSE, ",
          "pane = offline_pane))"
        ),
        environment()
      )

      lon_grid <- seq(lng_range[1], lng_range[2], length.out = 6)
      lat_grid <- seq(lat_range[1], lat_range[2], length.out = 6)
      for (longitude in lon_grid) {
        map <- .eval(
          paste0(
            "leaflet::addPolylines(map, ",
            "lng = c(longitude, longitude), lat = lat_range, ",
            "color = '#D6D3C9', weight = 0.7, opacity = 0.8, ",
            "group = group, ",
            "options = leaflet::pathOptions(interactive = FALSE, ",
            "pane = offline_pane))"
          ),
          environment()
        )
      }
      for (latitude in lat_grid) {
        map <- .eval(
          paste0(
            "leaflet::addPolylines(map, ",
            "lng = lng_range, lat = c(latitude, latitude), ",
            "color = '#D6D3C9', weight = 0.7, opacity = 0.8, ",
            "group = group, ",
            "options = leaflet::pathOptions(interactive = FALSE, ",
            "pane = offline_pane))"
          ),
          environment()
        )
      }

      map <- .add_report_basemap_recovery(map, group, mode)

      .eval(
        paste0(
          "leaflet::addScaleBar(map, position = 'bottomleft', ",
          "options = leaflet::scaleBarOptions(imperial = FALSE))"
        ),
        environment()
      )
    },
    setup = function(tz = NULL) {
      # add tz (time zone) to setting:
      if (is.null(tz)) {
        if (is.null(.self$setting$tz)) {
          if (!is.null(.self$data$settings$tz)) {
            .self$setting$tz <- .self$data$settings$tz
          } else {
            .self$setting$tz <- "UTC"
          }
        }
      } else {
        .self$setting$tz <- tz
      }
      #------------------------
      # adding new column (Year) to deployments data.frame:
      .self$data$deployments$Year <- .getYear(
        .self$data$deployments$deployment_interval
      )
      #----
      .y <- sort(.self$extractYears())
      ################
      # identify missing taxonomic information and retrieve "class" and "order"
      # from GBIF (it needs the taxize package)

      .w <- table(.self$data$observations$taxonID)
      .self$observed_counts <- dplyr::left_join(
        data.frame(taxonID = names(.w), count = as.numeric(.w)),
        .self$data$taxonomy,
        by = 'taxonID'
      )
      #-----
      .self$filter()
      ####################
      if (!'large_mammals' %in% names(.self$group_definition)) {
        if (
          any(c("Artiodactyla", "Carnivora") %in% .self$data$taxonomy$order)
        ) {
          .self$group_definition[['large_mammals']] <- list(
            order = c("Artiodactyla", "Carnivora"),
            domestic = FALSE,
            observationType = 'animal'
          )
        }
      }
      #-----
      if (!'domestic' %in% names(.self$group_definition)) {
        .self$group_definition[['domestic']] <- list(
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
      }
      #------
      if (
        !'wild_animals' %in% names(.self$group_definition) &&
          'domestic' %in% names(.self$group_definition)
      ) {
        .self$group_definition[['wild_animals']] <- list(
          scientificName = .self$data$taxonomy$scientificName[
            !.self$data$taxonomy$scientificName %in%
              .self$group_definition$domestic$scientificName
          ]
        )
      }
      #-----
      if (
        !'birds' %in% names(.self$group_definition) &&
          'Aves' %in% .self$data$taxonomy$class
      ) {
        .self$group_definition[['birds']] <- list(
          class = 'Aves',
          observationType = 'animal'
        )
      }

      if (
        !'reptiles' %in% names(.self$group_definition) &&
          'Reptilia' %in% .self$data$taxonomy$class
      ) {
        .self$group_definition[['reptiles']] <- list(
          class = 'Reptilia',
          observationType = 'animal'
        )
      }

      if (
        !'amphibians' %in% names(.self$group_definition) &&
          'Amphibia' %in% .self$data$taxonomy$class
      ) {
        .self$group_definition[['amphibians']] <- list(
          class = 'Amphibia',
          observationType = 'animal'
        )
      }

      if (
        !'wild_mammals' %in% names(.self$group_definition) &&
          'Mammalia' %in% .self$data$taxonomy$class &&
          'domestic' %in% names(.self$group_definition)
      ) {
        .w <- .self$data$taxonomy$class == "Mammalia" &
          (!.self$data$taxonomy$scientificName %in%
            .self$group_definition$domestic$scientificName) &
          grepl(" ", .self$data$taxonomy$scientificName, fixed = TRUE)
        if (length(.w) > 0) {
          .self$group_definition[['wild_mammals']] <- list(
            scientificName = .self$data$taxonomy$scientificName[.w]
          )
        }
      }
      #---
      if (
        !'human_observation' %in% names(.self$group_definition) &&
          "Homo sapiens" %in% .self$data$taxonomy$scientificName
      ) {
        .self$group_definition[['human_observation']] <- list(
          scientificName = "Homo sapiens",
          observationType = 'human'
        )
      }

      #####################

      #----------------- #Locations with Habitat --------------------------

      if (
        nrow(.self$habitat) > 0 &&
          !any(
            c('habitat', 'Habitat', 'Habitat_Type') %in%
              colnames(.self$data$locations)
          )
      ) {
        .self$data$locations <- .left_join(
          .self$data$locations,
          .self$habitat,
          by = "locationName"
        )
        if ('habitat' %in% tolower(colnames(.self$data$locations))) {
          colnames(.self$data$locations)[
            tolower(colnames(.self$data$locations)) == "habitat"
          ] <- "Habitat_Type"
        }
      }
      #-------

      .self$data_merged <- .camr_getMergedSummary(.self)
      #----

      .tmp <- lapply(.self$years, function(x) {
        .data_year <- .self$get_data_subset(x)
        if (!is.null(.data_year)) {
          # Number of unique camera trap locations
          number_camtraps <- length(unique(.data_year$locations$locationName))

          # Group deployments by location and find min/max dates
          deployments <- .data_year$deployments |>
            dplyr::group_by(locationID) |>
            dplyr::summarise(
              start_date = min(deploymentStart, na.rm = TRUE),
              end_date = max(deploymentEnd, na.rm = TRUE),
              .groups = "drop"
            )

          # Find the earliest and latest deployment dates
          earliest_start <- min(deployments$start_date, na.rm = TRUE)
          latest_end <- max(deployments$end_date, na.rm = TRUE)
          if (!is.null(.self$filterDuration) && .self$filterDuration > 0) {
            .fdur <- .self$filterDuration * 86400 # (24* 60 * 60) seconds!

            valid_end_dates <- deployments |>
              dplyr::filter(end_date >= (latest_end - .fdur))
            earliest_end <- min(valid_end_dates$end_date, na.rm = TRUE)
          } else {
            earliest_end <- min(deployments$end_date, na.rm = TRUE)
          }

          # Return the processed data as a list
          list(
            year = as.numeric(x),
            number_camtraps = number_camtraps,
            deployment_period = paste(
              format(earliest_start, "%Y-%m-%d"),
              "-",
              format(latest_end, "%Y-%m-%d")
            ),
            setup_period = paste(
              format(earliest_start, "%d %B"),
              "-",
              format(max(deployments$start_date), "%d %B")
            ),
            pickup_period = paste(
              format(earliest_end, "%B %d"),
              "-",
              format(latest_end, "%B %d")
            )
          )
        }
      })

      # Convert Camera Setup Data into a DataFrame
      .self$camera_setup <- dplyr::bind_rows(.tmp)
      #--------------
      #################
      .tax_obs <- .self$data$observations |>
        dplyr::select(-scientificName) |>
        dplyr::left_join(.self$data$taxonomy, by = "taxonID") |>
        dplyr::mutate(
          observation_date = as.Date(timestamp),
          observation_Year = .getYear(timestamp)
        )
      #-------

      .self$species_summary <- list()
      if (!is.null(names(.self$group_definition))) {
        for (n in names(.self$group_definition)) {
          if ('scientificName' %in% names(.self$group_definition[[n]])) {
            .self$species_summary[[n]] <- .summarize_species(
              .self,
              .tax_obs,
              scientificName = .self$group_definition[[n]]$scientificName
            )
          } else if (
            any(c('class', 'order') %in% names(.self$group_definition[[n]]))
          ) {
            if ('class' %in% names(.self$group_definition[[n]])) {
              if ('order' %in% names(.self$group_definition[[n]])) {
                if (
                  'domestic' %in%
                    names(.self$group_definition[[n]]) &&
                    is.logical(.self$group_definition[[n]]$domestic)
                ) {
                  if (
                    "observationType" %in% names(.self$group_definition[[n]])
                  ) {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      order = .self$group_definition[[n]]$order,
                      domestic = .self$group_definition[[n]]$domestic,
                      observationType = .self$group_definition[[
                        n
                      ]]$observationType
                    )
                  } else {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      order = .self$group_definition[[n]]$order,
                      domestic = .self$group_definition[[n]]$domestic
                    )
                  }
                } else {
                  if (
                    "observationType" %in% names(.self$group_definition[[n]])
                  ) {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      order = .self$group_definition[[n]]$order,
                      observationType = .self$group_definition[[
                        n
                      ]]$observationType
                    )
                  } else {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      order = .self$group_definition[[n]]$order
                    )
                  }
                }
              } else {
                if (
                  'domestic' %in%
                    names(.self$group_definition[[n]]) &&
                    is.logical(.self$group_definition[[n]]$domestic)
                ) {
                  if (
                    "observationType" %in% names(.self$group_definition[[n]])
                  ) {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      domestic = .self$group_definition[[n]]$domestic,
                      observationType = .self$group_definition[[
                        n
                      ]]$observationType
                    )
                  } else {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      domestic = .self$group_definition[[n]]$domestic
                    )
                  }
                } else {
                  if (
                    "observationType" %in% names(.self$group_definition[[n]])
                  ) {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class,
                      observationType = .self$group_definition[[
                        n
                      ]]$observationType
                    )
                  } else {
                    .self$species_summary[[n]] <- .summarize_species(
                      .self,
                      .tax_obs,
                      class = .self$group_definition[[n]]$class
                    )
                  }
                }
              }
            } else {
              if (
                'domestic' %in%
                  names(.self$group_definition[[n]]) &&
                  is.logical(.self$group_definition[[n]]$domestic)
              ) {
                if ("observationType" %in% names(.self$group_definition[[n]])) {
                  .self$species_summary[[n]] <- .summarize_species(
                    .self,
                    .tax_obs,
                    order = .self$group_definition[[n]]$order,
                    domestic = .self$group_definition[[n]]$domestic,
                    observationType = .self$group_definition[[
                      n
                    ]]$observationType
                  )
                } else {
                  .self$species_summary[[n]] <- .summarize_species(
                    .self,
                    .tax_obs,
                    order = .self$group_definition[[n]]$order,
                    domestic = .self$group_definition[[n]]$domestic
                  )
                }
              } else {
                if ("observationType" %in% names(.self$group_definition[[n]])) {
                  .self$species_summary[[n]] <- .summarize_species(
                    .self,
                    .tax_obs,
                    order = .self$group_definition[[n]]$order,
                    observationType = .self$group_definition[[
                      n
                    ]]$observationType
                  )
                } else {
                  .self$species_summary[[n]] <- .summarize_species(
                    .self,
                    .tax_obs,
                    order = .self$group_definition[[n]]$order
                  )
                }
              }
            }
          }
        }
      }

      #=============================
      # Attach summary counts to species_summary object
      .self$species_summary$count <- data.frame(
        Group = names(.self$species_summary),
        Count = vapply(
          .self$species_summary,
          function(x) nrow(x$site_list),
          integer(1)
        )
      )

      # add a Name column to be used in the report text:
      .self$species_summary$count$Name <- .self$species_summary$count$Group
      .w <- which(.self$species_summary$count$Group == 'wild_animals')
      if (length(.w) > 0) {
        .self$species_summary$count$Name[.w] <- 'wild species'
      }

      .w <- which(.self$species_summary$count$Group == 'wild_mammals')
      if (length(.w) > 0) {
        .self$species_summary$count$Name[.w] <- 'mammals'
      }

      .w <- which(.self$species_summary$count$Group == 'large_mammals')
      if (length(.w) > 0) {
        .self$species_summary$count$Name[.w] <- 'large mammals'
      }
      #------
      ####################

      # Capture summary stored in the reference class

      .station_col <- .pick_station_col(.self$data)

      # Yearly tables
      .year_keys <- stats::setNames(.self$years, .self$years)

      process_capture_data <- lapply(.year_keys, function(y) {
        .x <- .self$get_data_subset(y)
        .build_capture_table(.x, year_label = y, station_col = .station_col)
      })

      # Combine yearly data
      capture_df <- dplyr::bind_rows(process_capture_data)

      # Add total row block
      capture_data_total <- .build_capture_table(
        .self$data,
        year_label = "total",
        station_col = .station_col
      )

      capture_df <- dplyr::bind_rows(capture_df, capture_data_total)

      # Final column order for the field
      .self$capture <- capture_df |>
        dplyr::select(
          Species_Name,
          scientificName,
          Year,
          Captures,
          Capture_Rate,
          RAI,
          Locations
        )

      rm(
        process_capture_data,
        capture_data_total,
        capture_df,
        .station_col,
        .year_keys
      )
      gc()
      #-----------
      ############################
      # setting the focus_groups:
      if (
        !is.null(.self$setting$focus_groups) &&
          any(.self$setting$focus_groups %in% .self$species_summary$count$Group)
      ) {
        .self$setting$focus_groups <- .self$species_summary$count$Group[
          .self$species_summary$count$Group %in% .self$setting$focus_groups
        ]
      } else if (
        any(
          c(
            'wild_mammals',
            'large_mammals',
            'birds',
            'amphibians',
            'reptiles'
          ) %in%
            .self$species_summary$count$Group
        )
      ) {
        .self$setting$focus_groups <- .self$species_summary$count$Group[
          .self$species_summary$count$Group %in%
            c(
              'wild_mammals',
              'large_mammals',
              'birds',
              'amphibians',
              'reptiles'
            )
        ]
      }
      ############################
      if (!is.null(.self$setting$focus_groups)) {
        .sp <- .self$get_speciesNames(.self$setting$focus_groups)

        if (length(.self$.any_data_for_rem) == 0) {
          .self$.any_data_for_rem <- .any_data_for_rem(.self$data, angle_unit = .self$setting$rem_angle_unit)
        }
        .sp2 <- names(.self$.any_data_for_rem[.sp][.self$.any_data_for_rem[
          .sp
        ]])
        #----
        if (length(.sp) > 0) {
          .activity_warning <- new.env(parent = emptyenv())
          .activity_warning$seen <- FALSE
          for (n in .sp) {
            .w <- withCallingHandlers(.self$get_REM(n), warning = function(w) {
              # Limit only this dependency diagnostic to once per setup call.
              if (identical(conditionMessage(w), paste0(
                'The "activity" package is not installed; it is required ',
                "for REM activity-model estimation. ",
                "Install it with install.packages('activity') and retry."
              ))) {
                if (.activity_warning$seen) invokeRestart("muffleWarning")
                .activity_warning$seen <- TRUE
              }
            })
          }
          rm(.w, .sp, n)
          gc()
        } else {
          rm(.sp)
        }
      }
      #-------

      .tmp <- lapply(.self$years, function(x) {
        .data_year <- .self$get_data_subset(x)
        # Extract deployment start and end dates
        start_dates <- .data_year$deployments$deploymentStart
        end_dates <- .data_year$deployments$deploymentEnd

        # Group deployments by location
        deployments_grouped <- .data_year$deployments |>
          dplyr::group_by(locationID) |>
          dplyr::summarise(
            start_date = min(deploymentStart, na.rm = TRUE),
            end_date = max(deploymentEnd, na.rm = TRUE),
            .groups = "drop"
          )

        # Identify latest deployment end date
        latest_end <- max(deployments_grouped$end_date, na.rm = TRUE)

        # 5-days*24h*60m*60s -> 432000 sec.

        # Count failed cameras (stopped >5 days before the latest end date)
        failed_cameras <- sum(
          deployments_grouped$end_date < (latest_end - 432000),
          na.rm = TRUE
        )

        # Compute runtime in days
        deployments_grouped <- deployments_grouped |>
          dplyr::mutate(
            runtime_days = as.numeric(end_date - start_date, units = "days")
          )

        # Calculate key statistics
        average_runtime <- mean(
          deployments_grouped$runtime_days,
          na.rm = TRUE
        ) |>
          round(0)
        runtime_range <- range(
          deployments_grouped$runtime_days,
          na.rm = TRUE
        ) |>
          round(0)
        runtime_range <- paste(runtime_range[1], "-", runtime_range[2])
        total_runtime_days <- round(sum(
          deployments_grouped$runtime_days,
          na.rm = TRUE
        ))
        total_runtime_years <- round(total_runtime_days / 365, 2)

        # Return statistics as a list
        list(
          year = as.numeric(x),
          failed_cameras = failed_cameras,
          average_runtime = average_runtime,
          runtime_range = runtime_range,
          total_runtime_days = total_runtime_days,
          total_runtime_years = total_runtime_years
        )
      })
      #---
      .self$camera_stats <- dplyr::bind_rows(.tmp)
      #------------
      # Calculate observation statistics for each year
      .tmp <- lapply(.self$years, function(x) {
        .data_year <- .self$get_data_subset(x)
        list(
          year = as.numeric(x),
          # Total number of photos (media files).
          number_of_photos = nrow(.data_year$media),
          number_of_observations = dplyr::n_distinct(
            .data_year$observations$observationID
          ), # Unique observations
          number_of_sequences = dplyr::n_distinct(
            .data_year$observations$sequenceID
          ), # Unique sequences
          number_of_animals = sum(
            .data_year$observations$observationType == "animal",
            na.rm = TRUE
          ) # Animal observations
        )
      })

      #---
      .self$observation_stats <- dplyr::bind_rows(.tmp)
      #-----------
      # Calculate observation statistics for each year
      .tmp <- lapply(.self$years, function(x) {
        .data_year <- .self$get_data_subset(x)
        # Total species count
        total_species <- length(unique(.data_year$taxonomy$scientificName))

        # Filter Wild Mammals (excluding domestic species)
        wild_mammals <- .data_year$taxonomy |>
          dplyr::filter(
            class == "Mammalia",
            scientificName %in% .self$frequent_species$scientificName
          )

        # Count unique wild mammals
        number_of_wild_mammals <- length(unique(wild_mammals$scientificName))
        list(
          year = as.numeric(x),
          total_species = total_species,
          number_of_wild_mammals = number_of_wild_mammals
        )
      })

      #---
      .self$species_stats <- dplyr::bind_rows(.tmp)
      #----------------------
      #----------------------
      ###### Average sun time:
      if (.require('suncalc')) {
        # Earlier versions derived these values from deployment_interval.
        # deploymentStart and deploymentEnd are now used directly.
        .s <- as.character(.self$data$deployments$deploymentStart)
        .e <- as.character(.self$data$deployments$deploymentEnd)
        #names(.s) <- names(.e) <-NULL

        if (any(.s == "NA", na.rm = TRUE)) {
          .s[.s == "NA"] <- NA
        }
        if (any(.e == "NA", na.rm = TRUE)) {
          .e[.e == "NA"] <- NA
        }

        deploy_dates <- data.frame(start = as.Date(.s), end = as.Date(.e))

        # Build sun_input and compute sunlight times
        sun_input <- data.frame(
          date = seq(
            min(deploy_dates$start, na.rm = TRUE),
            max(deploy_dates$end, na.rm = TRUE),
            by = "day"
          ),
          lat = mean(.self$data$locations$latitude, na.rm = TRUE),
          lon = mean(.self$data$locations$longitude, na.rm = TRUE)
        )
        #====
        .sun_times <- .eval(
          paste0(
            'suncalc::getSunlightTimes(data = sun_input, ',
            'keep = c("sunrise", "sunset"), tz = .self$setting$tz)'
          ),
          env = environment()
        )

        # Convert to numeric hours
        .sun_times$sunrise_hour <- .get_hour(.sun_times$sunrise, tz = .self$setting$tz)
        .sun_times$sunset_hour <- .get_hour(.sun_times$sunset, tz = .self$setting$tz)

        # Compute yearly averages
        avg_sun_times <- .sun_times |>
          dplyr::mutate(year = .getYear(date)) |>
          dplyr::group_by(year) |>
          dplyr::summarise(
            avg_sunrise = mean(sunrise_hour, na.rm = TRUE),
            avg_sunset = mean(sunset_hour, na.rm = TRUE)
          )
        #----
        .self$sun_times <- as.data.frame(avg_sun_times)

        rm(avg_sun_times, .sun_times, sun_input, deploy_dates, .s, .e)
      } else {
        warning(
          'The "suncalc" package is not installed; it is required for ',
          'the analysis of activity patterns. Install it manually or use ',
          'camtrapReport::install_all().'
        )
      }
      #------------

      # Captures per species and site, with scientificName

      if (nrow(.self$habitat) > 0) {
        taxonomy_names <- .self$data$taxonomy |>
          dplyr::select(taxonID, scientificName)

        caps_by_site <- .captures(.self$data, by = "locationName") |>
          dplyr::select(-scientificName) |>
          dplyr::left_join(
            taxonomy_names,
            by = "taxonID"
          )

        obs_with_habitat <- caps_by_site |>
          dplyr::left_join(.self$data$locations, by = "locationName")

        summary_by_species_habitat <- obs_with_habitat |>
          dplyr::group_by(
            class,
            order,
            Habitat_Type,
            taxonID,
            scientificName
          ) |>
          dplyr::summarise(
            captures = sum(captures, na.rm = TRUE),
            effort = sum(effort, na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::mutate(
            capture_rate = captures / as.numeric(effort)
          ) |>
          dplyr::select(
            class,
            order,
            Habitat_Type,
            taxonID,
            scientificName,
            captures,
            effort,
            capture_rate
          ) |>
          dplyr::arrange(scientificName, Habitat_Type)

        .self$species_summary_by_habitat <- as.data.frame(
          summary_by_species_habitat
        )

        rm(caps_by_site, obs_with_habitat, summary_by_species_habitat)
        gc()
      }
      #-----

      .module_dir <- .section_dir("camtrapReport")

      mods <- .read_modules(
        level0 = c(
          "introduction",
          "methods",
          "results",
          "acknowledgements",
          "appendix"
        ),
        package = "camtrapReport",
        dir = .module_dir,
        write_info = FALSE
      )

      .self$reportObjectElements$Modules <- mods
      .self$reportObjectElements$Modules_info <- attributes(mods)$info
      .self$reportObjectElements$Modules_info$tested <- NA
      #-----------
      .module_dir <- system.file("statusSections", package = "camtrapReport")

      mods <- .read_modules(
        level0 = c(
          "abstract",
          "spatial",
          "temporal",
          "availability",
          "validation",
          "annotation",
          "observation_type",
          "acknowledge"
        ),
        package = "camtrapReport",
        dir = .module_dir,
        write_info = FALSE
      )

      .self$reportObjectElements$Status_modules <- mods
      .self$reportObjectElements$Status_modules_info <- attributes(mods)$info
      .self$reportObjectElements$Status_modules_info$tested <- NA

      # Profiles only select from the two immutable module pools above. The
      # reportObjects fields remain transient trees assembled for rendering.
      .self$reportObjectElements$Profiles <- .read_profiles()

      .taxonomy <- .self$data$taxonomy
      .recorded <- .taxonomy$scientificName %in%
        .self$data$observations$scientificName &
        grepl(" ", .taxonomy$scientificName, fixed = TRUE)
      .missing_class <- is.na(.taxonomy$class) |
        !nzchar(trimws(as.character(.taxonomy$class)))
      .n_missing <- sum(.recorded & .missing_class)
      if (.n_missing > 0L) {
        message(
          "Taxonomic class is unavailable for ", .n_missing,
          " recorded taxa. Class-dependent groups and mammal counts may be ",
          "incomplete; missing classification does not indicate ecological ",
          "absence. Supply source classifications or explicitly enable GBIF ",
          "enrichment and rebuild with update = TRUE."
        )
      }

      message('Setup is done!')
    },
    show = function() {
      cat('Camera trap Object for the site :', .self$siteName, '\n')
      cat('=====================================================', '\n')
      cat(
        'Total number of sequences       : ',
        sum(.self$observation_stats$number_of_sequences, na.rm = TRUE),
        '\n'
      )
      cat(
        'Total number of observations    : ',
        sum(.self$observation_stats$number_of_observations, na.rm = TRUE),
        '\n'
      )
      cat(
        'Total number of animals         : ',
        sum(.self$observation_stats$number_of_animals, na.rm = TRUE),
        '\n'
      )
      cat(
        'Total number of detected species: ',
        .self$data_status$Species$Keep_sp_n,
        '\n'
      )
      cat(
        'Date/time (years) with data     : ',
        .paste_comma_and(.self$observation_stats$year),
        '\n'
      )
      cat('-----------------------------------------------------\n')
    },
    filter = function() {
      # filter uses keep/exclude conditions and filterCount to extract
      # frequent_species data.frame (assigned to the field with the same name)
      # The selected species names are later used to subset analysis data.

      if (
        length(.self$filterExclude) > 0 ||
          length(.self$filterKeep) > 0 ||
          length(.self$filterCount) > 0
      ) {
        w1 <- w2 <- w3 <- w4 <- TRUE
        if (
          length(.self$filterKeep) > 0 &&
            'order' %in% names(.self$filterKeep) &&
            !all(is.na(.self$data$taxonomy$order))
        ) {
          w1 <- .self$data$taxonomy$order %in% .self$filterKeep$order
        }

        if (length(.self$filterExclude) > 0) {
          .n <- names(.self$filterExclude)
          .n <- .n[.n %in% colnames(.self$data$taxonomy)]
          if (length(.n) > 0) {
            for (nn in .n) {
              w2 <- w2 &
                !(.self$data$taxonomy[[nn]] %in% .self$filterExclude[[nn]])
            }
          }
        }
        #----
        # observationType filtering is handled by the general loop below.

        if (
          length(.self$filterKeep) > 0 &&
            any(names(.self$filterKeep) %in% colnames(.self$data$observations))
        ) {
          for (.n in names(.self$filterKeep)) {
            if (
              .n %in%
                colnames(.self$data$observations) &&
                !is.null(.self$filterKeep[[.n]])
            ) {
              w3 <- w3 &
                (.self$data$observations[[.n]] %in% .self$filterKeep[[.n]])
            }
          }
        }
        #---

        w3 <- .self$data$taxonomy$taxonID %in%
          .self$data$observations$taxonID[w3]
        if (length(.self$filterCount) > 0) {
          w4 <- .self$data$taxonomy$taxonID %in%
            (.self$observed_counts$taxonID[
              .self$observed_counts$count > .self$filterCount[1]
            ])
        }
        w <- w1 & w2 & w3 & w4
        .self$frequent_species <- data.frame(
          scientificName = .self$data$taxonomy$scientificName[w],
          vernacularNames.eng = if (
            "vernacularNames.eng" %in% names(.self$data$taxonomy)
          ) {
            .self$data$taxonomy$vernacularNames.eng[w]
          } else {
            rep(NA_character_, nrow(.self$data$taxonomy))[w]
          }
        )
      } else {
        warning(
          '\nNo filtering condition is specified in the "filterExclude" ',
          'or "filterKeep" fields!'
        )
      }
    },
    addReportObject = function(x) {
      # add either text or Rchunk object to reportObjects list
      .done <- FALSE
      if (inherits(x, '.textSection')) {
        if (is.null(x@parent) || x@parent == "" || x@parent == ".root") {
          x@headLevel <- 1
          if (is.list(.self$reportObjects[[x@name]])) {
            .self$reportObjects[[x@name]][[x@name]] <- x
          } else {
            .self$reportObjects[[x@name]] <- x
          }
          .done <- TRUE
        } else {
          if (x@parent %in% names(.self$reportObjects)) {
            x@headLevel <- 2
            if (is.list(.self$reportObjects[[x@parent]])) {
              .self$reportObjects[[x@parent]][[x@name]] <- x
              .done <- TRUE
            } else {
              .tmp <- list()
              .tmp[[
                .self$reportObjects[[x@parent]]@name
              ]] <- .self$reportObjects[[x@parent]]
              .self$reportObjects[[x@parent]] <- .tmp
              .self$reportObjects[[x@parent]][[x@name]] <- x
              .done <- TRUE
            }
          } else {
            for (.n in names(.self$reportObjects)) {
              .tmp <- .self$reportObjects[[.n]]
              if (is.list(.tmp)) {
                if (x@parent %in% names(.tmp)) {
                  x@headLevel <- 3
                  if (is.list(.tmp[[x@parent]])) {
                    .self$reportObjects[[.n]][[x@parent]][[x@name]] <- x
                    .done <- TRUE
                  } else {
                    .tmp <- list()
                    .tmp[[
                      .self$reportObjects[[.n]][[x@parent]]@name
                    ]] <- .self$reportObjects[[.n]][[x@parent]]
                    .self$reportObjects[[.n]][[x@parent]] <- .tmp
                    .self$reportObjects[[.n]][[x@parent]][[x@name]] <- x
                    .done <- TRUE
                  }
                }
              } else if (inherits(.tmp, '.textSection')) {
                if (x@parent == .tmp@name) {
                  x@headLevel <- 2
                  .tmp <- list()
                  .tmp[[
                    .self$reportObjects[[.n]]@name
                  ]] <- .self$reportObjects[[.n]]
                  .self$reportObjects[[.n]] <- .tmp
                  .self$reportObjects[[.n]][[x@parent]][[x@name]] <- x
                  .done <- TRUE
                }
              }
            }
          }
        }

        if (!.done) {
          stop('The text section is not added (the "parent" is unknown...)!')
        }
      } else if (inherits(x, '.Rchunk')) {
        .added <- FALSE
        if (x@parent %in% names(.self$reportObjects)) {
          if (is.list(.self$reportObjects[[x@parent]])) {
            .tmp <- vapply(
              .self$reportObjects[[x@parent]],
              function(.x) .x@name,
              character(1)
            )
            .w <- which(.tmp == x@parent)
            if (length(.w) > 1) {
              if (is.null(.self$reportObjects[[x@parent]][[.w[1]]]@Rchunk)) {
                .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk <- x
                .added <- TRUE
              } else {
                if (is.list(.self$reportObjects[[x@parent]][[.w[1]]]@Rchunk)) {
                  if (
                    length(.self$reportObjects[[x@parent]][[.w[1]]]@Rchunk) > 0
                  ) {
                    .n <- vapply(
                      .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk,
                      function(x) x@name,
                      character(1)
                    )
                    if (x@name %in% .n) {
                      .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk[[match(
                        x@name,
                        .n
                      )]] <- x
                      .added <- TRUE
                    } else {
                      .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                        x@name
                      ]] <- x
                      .added <- TRUE
                    }
                  } else {
                    .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                      x@name
                    ]] <- x
                    .added <- TRUE
                  }
                } else {
                  if (
                    .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk@name ==
                      x@name
                  ) {
                    .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk <- x
                    .added <- TRUE
                  } else {
                    .tmp <- list()
                    .tmp[[
                      .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk@name
                    ]] <- .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk
                    .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk <- .tmp
                    .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                      x@name
                    ]] <- x
                    .added <- TRUE
                  }
                }
              }
            }
          } else {
            if (is.null(.self$reportObjects[[x@parent]]@Rchunk)) {
              .self$reportObjects[[x@parent]]@Rchunk <- x
              .added <- TRUE
            } else {
              if (is.list(.self$reportObjects[[x@parent]]@Rchunk)) {
                if (length(.self$reportObjects[[x@parent]]@Rchunk) > 0) {
                  .n <- vapply(
                    .self$reportObjects[[x@parent]]@Rchunk,
                    function(x) x@name,
                    character(1)
                  )
                  if (x@name %in% .n) {
                    .self$reportObjects[[x@parent]]@Rchunk[[match(
                      x@name,
                      .n
                    )]] <- x
                    .added <- TRUE
                  } else {
                    .self$reportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                    .added <- TRUE
                  }
                } else {
                  .self$reportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                  .added <- TRUE
                }
              } else {
                if (.self$reportObjects[[x@parent]]@Rchunk@name == x@name) {
                  .self$reportObjects[[x@parent]]@Rchunk <- x
                  .added <- TRUE
                } else {
                  .tmp <- list()
                  .tmp[[
                    .self$reportObjects[[x@parent]]@Rchunk@name
                  ]] <- .self$reportObjects[[x@parent]]@Rchunk
                  .self$reportObjects[[x@parent]]@Rchunk <- .tmp
                  .self$reportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                  .added <- TRUE
                }
              }
            }
          }
        } else {
          for (.n in names(.self$reportObjects)) {
            if (is.list(.self$reportObjects[[.n]])) {
              if (x@parent %in% names(.self$reportObjects[[.n]])) {
                if (is.list(.self$reportObjects[[.n]][[x@parent]])) {
                  .tmp <- vapply(
                    .self$reportObjects[[.n]][[x@parent]],
                    function(.x) .x@name,
                    character(1)
                  )
                  .w <- which(.tmp == x@parent)
                  if (length(.w) > 1) {
                    if (
                      is.null(
                        .self$reportObjects[[.n]][[x@parent]][[.w[1]]]@Rchunk
                      )
                    ) {
                      .self$reportObjects[[.n]][[x@parent]][[.w[1]]]@Rchunk <- x
                      .added <- TRUE
                      break
                    } else {
                      if (
                        is.list(
                          .self$reportObjects[[.n]][[x@parent]][[.w[1]]]@Rchunk
                        )
                      ) {
                        if (
                          length(
                            .self$reportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk
                          ) >
                            0
                        ) {
                          .nn <- vapply(
                            .self$reportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk,
                            function(x) x@name,
                            character(1)
                          )
                          if (x@name %in% .nn) {
                            .self$reportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk[[match(x@name, .nn)]] <- x
                            .added <- TRUE
                            break
                          } else {
                            .self$reportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk[[x@name]] <- x
                            .added <- TRUE
                            break
                          }
                        } else {
                          .self$reportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk[[x@name]] <- x
                          .added <- TRUE
                          break
                        }
                      } else {
                        if (
                          .self$reportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk@name ==
                            x@name
                        ) {
                          .self$reportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk <- x
                          .added <- TRUE
                          break
                        } else {
                          .tmp <- list()
                          .tmp[[
                            .self$reportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk@name
                          ]] <- .self$reportObjects[[x@parent]][[.w[1]]]@Rchunk
                          .self$reportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk <- .tmp
                          .self$reportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk[[x@name]] <- x
                          .added <- TRUE
                          break
                        }
                      }
                    }
                  }
                } else {
                  if (is.null(.self$reportObjects[[.n]][[x@parent]]@Rchunk)) {
                    .self$reportObjects[[.n]][[x@parent]]@Rchunk <- x
                    .added <- TRUE
                    break
                  } else {
                    if (is.list(.self$reportObjects[[.n]][[x@parent]]@Rchunk)) {
                      if (
                        length(.self$reportObjects[[.n]][[x@parent]]@Rchunk) > 0
                      ) {
                        .nn <- vapply(
                          .self$reportObjects[[.n]][[x@parent]]@Rchunk,
                          function(x) x@name,
                          character(1)
                        )
                        if (x@name %in% .nn) {
                          .self$reportObjects[[.n]][[x@parent]]@Rchunk[[.nn[
                            .nn == x@name
                          ]]] <- x
                          .added <- TRUE
                          break
                        } else {
                          .self$reportObjects[[.n]][[x@parent]]@Rchunk[[
                            x@name
                          ]] <- x
                          .added <- TRUE
                          break
                        }
                      } else {
                        .self$reportObjects[[.n]][[x@parent]]@Rchunk[[
                          x@name
                        ]] <- x
                        .added <- TRUE
                        break
                      }
                    } else {
                      if (
                        .self$reportObjects[[.n]][[x@parent]]@Rchunk@name ==
                          x@name
                      ) {
                        .self$reportObjects[[.n]][[x@parent]]@Rchunk <- x
                        .added <- TRUE
                        break
                      } else {
                        .tmp <- list()
                        .tmp[[
                          .self$reportObjects[[.n]][[x@parent]]@Rchunk@name
                        ]] <- .self$reportObjects[[.n]][[x@parent]]@Rchunk
                        .self$reportObjects[[.n]][[x@parent]]@Rchunk <- .tmp
                        .self$reportObjects[[.n]][[x@parent]]@Rchunk[[
                          x@name
                        ]] <- x
                        .added <- TRUE
                        break
                      }
                    }
                  }
                }
              } else {
                for (.nn in names(.self$reportObjects[[.n]])) {
                  if (is.list(.self$reportObjects[[.n]][[.nn]])) {
                    if (x@parent %in% names(.self$reportObjects[[.n]][[.nn]])) {
                      if (
                        is.list(.self$reportObjects[[.n]][[.nn]][[x@parent]])
                      ) {
                        .tmp <- vapply(
                          .self$reportObjects[[.n]][[.nn]][[x@parent]],
                          function(.x) .x@name,
                          character(1)
                        )
                        .w <- which(.tmp == x@parent)
                        if (length(.w) > 1) {
                          if (
                            is.null(
                              .self$reportObjects[[.n]][[.nn]][[x@parent]][[.w[
                                1
                              ]]]@Rchunk
                            )
                          ) {
                            .self$reportObjects[[.n]][[.nn]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk <- x
                            .added <- TRUE
                            break
                          } else {
                            if (
                              is.list(
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk
                              )
                            ) {
                              if (
                                length(
                                  .self$reportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk
                                ) >
                                  0
                              ) {
                                .nnn <- vapply(
                                  .self$reportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk,
                                  function(x) x@name,
                                  character(1)
                                )
                                if (x@name %in% .nnn) {
                                  .self$reportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk[[match(x@name, .nnn)]] <- x
                                  .added <- TRUE
                                  break
                                } else {
                                  .self$reportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                  .added <- TRUE
                                  break
                                }
                              } else {
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            } else {
                              if (
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk@name ==
                                  x@name
                              ) {
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk <- x
                                .added <- TRUE
                                break
                              } else {
                                .tmp <- list()
                                .tmp[[
                                  .self$reportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk@name
                                ]] <- .self$reportObjects[[x@parent]][[.w[
                                  1
                                ]]]@Rchunk
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk <- .tmp
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            }
                          }
                        }
                      } else {
                        if (
                          is.null(
                            .self$reportObjects[[.n]][[.nn]][[x@parent]]@Rchunk
                          )
                        ) {
                          .self$reportObjects[[.n]][[.nn]][[
                            x@parent
                          ]]@Rchunk <- x
                          .added <- TRUE
                          break
                        } else {
                          if (
                            is.list(
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk
                            )
                          ) {
                            if (
                              length(
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk
                              ) >
                                0
                            ) {
                              .nnn <- vapply(
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk,
                                function(x) x@name,
                                character(1)
                              )
                              if (x@name %in% .nnn) {
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk[[.nnn[.nnn == x@name]]] <- x
                                .added <- TRUE
                                break
                              } else {
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            } else {
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk[[x@name]] <- x
                              .added <- TRUE
                              break
                            }
                          } else {
                            if (
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk@name ==
                                x@name
                            ) {
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk <- x
                              .added <- TRUE
                              break
                            } else {
                              .tmp <- list()
                              .tmp[[
                                .self$reportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk@name
                              ]] <- .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk <- .tmp
                              .self$reportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk[[x@name]] <- x
                              .added <- TRUE
                              break
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            } else {
              if (.self$reportObjects[[.n]]@name == x@parent) {
                if (is.null(.self$reportObjects[[.n]]@Rchunk)) {
                  .self$reportObjects[[.n]]@Rchunk <- x
                  .added <- TRUE
                  break
                } else {
                  if (is.list(.self$reportObjects[[.n]]@Rchunk)) {
                    if (length(.self$reportObjects[[.n]]@Rchunk) > 0) {
                      .nn <- vapply(
                        .self$reportObjects[[.n]]@Rchunk,
                        function(x) x@name,
                        character(1)
                      )
                      if (x@name %in% .nn) {
                        .self$reportObjects[[.n]]@Rchunk[[.nn[
                          .nn == x@name
                        ]]] <- x
                        .added <- TRUE
                        break
                      } else {
                        .self$reportObjects[[.n]]@Rchunk[[x@name]] <- x
                        .added <- TRUE
                        break
                      }
                    } else {
                      .self$reportObjects[[.n]]@Rchunk[[x@name]] <- x
                      .added <- TRUE
                      break
                    }
                  } else {
                    if (.self$reportObjects[[.n]]@Rchunk@name == x@name) {
                      .self$reportObjects[[.n]]@Rchunk <- x
                      .added <- TRUE
                      break
                    } else {
                      .tmp <- list()
                      .tmp[[
                        .self$reportObjects[[.n]]@Rchunk@name
                      ]] <- .self$reportObjects[[.n]]@Rchunk
                      .self$reportObjects[[.n]]@Rchunk <- .tmp
                      .self$reportObjects[[.n]]@Rchunk[[x@name]] <- x
                      .added <- TRUE
                      break
                    }
                  }
                }
              }
            }
          }
        }
        #----
        # The caller inspects .added to determine whether insertion succeeded.
      }
    },
    addStatusReportObject = function(x) {
      # add either text or Rchunk object to reportObjects list
      .done <- FALSE
      if (inherits(x, '.textSection')) {
        if (is.null(x@parent) || x@parent == "" || x@parent == ".root") {
          x@headLevel <- 1
          if (is.list(.self$statusReportObjects[[x@name]])) {
            .self$statusReportObjects[[x@name]][[x@name]] <- x
          } else {
            .self$statusReportObjects[[x@name]] <- x
          }
          .done <- TRUE
        } else {
          if (x@parent %in% names(.self$statusReportObjects)) {
            x@headLevel <- 2
            if (is.list(.self$statusReportObjects[[x@parent]])) {
              .self$statusReportObjects[[x@parent]][[x@name]] <- x
              .done <- TRUE
            } else {
              .tmp <- list()
              .tmp[[
                .self$statusReportObjects[[x@parent]]@name
              ]] <- .self$statusReportObjects[[x@parent]]
              .self$statusReportObjects[[x@parent]] <- .tmp
              .self$statusReportObjects[[x@parent]][[x@name]] <- x
              .done <- TRUE
            }
          } else {
            for (.n in names(.self$statusReportObjects)) {
              .tmp <- .self$statusReportObjects[[.n]]
              if (is.list(.tmp)) {
                if (x@parent %in% names(.tmp)) {
                  x@headLevel <- 3
                  if (is.list(.tmp[[x@parent]])) {
                    .self$statusReportObjects[[.n]][[x@parent]][[x@name]] <- x
                    .done <- TRUE
                  } else {
                    .tmp <- list()
                    .tmp[[
                      .self$statusReportObjects[[.n]][[x@parent]]@name
                    ]] <- .self$statusReportObjects[[.n]][[x@parent]]
                    .self$statusReportObjects[[.n]][[x@parent]] <- .tmp
                    .self$statusReportObjects[[.n]][[x@parent]][[x@name]] <- x
                    .done <- TRUE
                  }
                }
              } else if (inherits(.tmp, '.textSection')) {
                if (x@parent == .tmp@name) {
                  x@headLevel <- 2
                  .tmp <- list()
                  .tmp[[
                    .self$statusReportObjects[[.n]]@name
                  ]] <- .self$statusReportObjects[[.n]]
                  .self$statusReportObjects[[.n]] <- .tmp
                  .self$statusReportObjects[[.n]][[x@parent]][[x@name]] <- x
                  .done <- TRUE
                }
              }
            }
          }
        }

        if (!.done) {
          stop('The text section is not added (the "parent" is unknown...)!')
        }
      } else if (inherits(x, '.Rchunk')) {
        .added <- FALSE
        if (x@parent %in% names(.self$statusReportObjects)) {
          if (is.list(.self$statusReportObjects[[x@parent]])) {
            .tmp <- vapply(
              .self$statusReportObjects[[x@parent]],
              function(.x) .x@name,
              character(1)
            )
            .w <- which(.tmp == x@parent)
            if (length(.w) > 1) {
              if (
                is.null(.self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk)
              ) {
                .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk <- x
                .added <- TRUE
              } else {
                if (
                  is.list(.self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk)
                ) {
                  if (
                    length(
                      .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk
                    ) >
                      0
                  ) {
                    .n <- vapply(
                      .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk,
                      function(x) x@name,
                      character(1)
                    )
                    if (x@name %in% .n) {
                      .self$statusReportObjects[[x@parent]][[.w[
                        1
                      ]]]@Rchunk[[match(x@name, .n)]] <- x
                      .added <- TRUE
                    } else {
                      .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                        x@name
                      ]] <- x
                      .added <- TRUE
                    }
                  } else {
                    .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                      x@name
                    ]] <- x
                    .added <- TRUE
                  }
                } else {
                  if (
                    .self$statusReportObjects[[x@parent]][[.w[
                      1
                    ]]]@Rchunk@name ==
                      x@name
                  ) {
                    .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk <- x
                    .added <- TRUE
                  } else {
                    .tmp <- list()
                    .tmp[[
                      .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk@name
                    ]] <- .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk
                    .self$statusReportObjects[[x@parent]][[.w[
                      1
                    ]]]@Rchunk <- .tmp
                    .self$statusReportObjects[[x@parent]][[.w[1]]]@Rchunk[[
                      x@name
                    ]] <- x
                    .added <- TRUE
                  }
                }
              }
            }
          } else {
            if (is.null(.self$statusReportObjects[[x@parent]]@Rchunk)) {
              .self$statusReportObjects[[x@parent]]@Rchunk <- x
              .added <- TRUE
            } else {
              if (is.list(.self$statusReportObjects[[x@parent]]@Rchunk)) {
                if (length(.self$statusReportObjects[[x@parent]]@Rchunk) > 0) {
                  .n <- vapply(
                    .self$statusReportObjects[[x@parent]]@Rchunk,
                    function(x) x@name,
                    character(1)
                  )
                  if (x@name %in% .n) {
                    .self$statusReportObjects[[x@parent]]@Rchunk[[match(
                      x@name,
                      .n
                    )]] <- x
                    .added <- TRUE
                  } else {
                    .self$statusReportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                    .added <- TRUE
                  }
                } else {
                  .self$statusReportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                  .added <- TRUE
                }
              } else {
                if (
                  .self$statusReportObjects[[x@parent]]@Rchunk@name == x@name
                ) {
                  .self$statusReportObjects[[x@parent]]@Rchunk <- x
                  .added <- TRUE
                } else {
                  .tmp <- list()
                  .tmp[[
                    .self$statusReportObjects[[x@parent]]@Rchunk@name
                  ]] <- .self$statusReportObjects[[x@parent]]@Rchunk
                  .self$statusReportObjects[[x@parent]]@Rchunk <- .tmp
                  .self$statusReportObjects[[x@parent]]@Rchunk[[x@name]] <- x
                  .added <- TRUE
                }
              }
            }
          }
        } else {
          for (.n in names(.self$statusReportObjects)) {
            if (is.list(.self$statusReportObjects[[.n]])) {
              if (x@parent %in% names(.self$statusReportObjects[[.n]])) {
                if (is.list(.self$statusReportObjects[[.n]][[x@parent]])) {
                  .tmp <- vapply(
                    .self$statusReportObjects[[.n]][[x@parent]],
                    function(.x) .x@name,
                    character(1)
                  )
                  .w <- which(.tmp == x@parent)
                  if (length(.w) > 1) {
                    if (
                      is.null(
                        .self$statusReportObjects[[.n]][[x@parent]][[.w[
                          1
                        ]]]@Rchunk
                      )
                    ) {
                      .self$statusReportObjects[[.n]][[x@parent]][[.w[
                        1
                      ]]]@Rchunk <- x
                      .added <- TRUE
                      break
                    } else {
                      if (
                        is.list(
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk
                        )
                      ) {
                        if (
                          length(
                            .self$statusReportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk
                          ) >
                            0
                        ) {
                          .nn <- vapply(
                            .self$statusReportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk,
                            function(x) x@name,
                            character(1)
                          )
                          if (x@name %in% .nn) {
                            .self$statusReportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk[[match(x@name, .nn)]] <- x
                            .added <- TRUE
                            break
                          } else {
                            .self$statusReportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk[[x@name]] <- x
                            .added <- TRUE
                            break
                          }
                        } else {
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk[[x@name]] <- x
                          .added <- TRUE
                          break
                        }
                      } else {
                        if (
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk@name ==
                            x@name
                        ) {
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk <- x
                          .added <- TRUE
                          break
                        } else {
                          .tmp <- list()
                          .tmp[[
                            .self$statusReportObjects[[.n]][[x@parent]][[.w[
                              1
                            ]]]@Rchunk@name
                          ]] <- .self$statusReportObjects[[x@parent]][[.w[
                            1
                          ]]]@Rchunk
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk <- .tmp
                          .self$statusReportObjects[[.n]][[x@parent]][[.w[
                            1
                          ]]]@Rchunk[[x@name]] <- x
                          .added <- TRUE
                          break
                        }
                      }
                    }
                  }
                } else {
                  if (
                    is.null(.self$statusReportObjects[[.n]][[x@parent]]@Rchunk)
                  ) {
                    .self$statusReportObjects[[.n]][[x@parent]]@Rchunk <- x
                    .added <- TRUE
                    break
                  } else {
                    if (
                      is.list(
                        .self$statusReportObjects[[.n]][[x@parent]]@Rchunk
                      )
                    ) {
                      if (
                        length(
                          .self$statusReportObjects[[.n]][[x@parent]]@Rchunk
                        ) >
                          0
                      ) {
                        .nn <- vapply(
                          .self$statusReportObjects[[.n]][[x@parent]]@Rchunk,
                          function(x) x@name,
                          character(1)
                        )
                        if (x@name %in% .nn) {
                          .self$statusReportObjects[[.n]][[
                            x@parent
                          ]]@Rchunk[[.nn[.nn == x@name]]] <- x
                          .added <- TRUE
                          break
                        } else {
                          .self$statusReportObjects[[.n]][[x@parent]]@Rchunk[[
                            x@name
                          ]] <- x
                          .added <- TRUE
                          break
                        }
                      } else {
                        .self$statusReportObjects[[.n]][[x@parent]]@Rchunk[[
                          x@name
                        ]] <- x
                        .added <- TRUE
                        break
                      }
                    } else {
                      if (
                        .self$statusReportObjects[[.n]][[
                          x@parent
                        ]]@Rchunk@name ==
                          x@name
                      ) {
                        .self$statusReportObjects[[.n]][[x@parent]]@Rchunk <- x
                        .added <- TRUE
                        break
                      } else {
                        .tmp <- list()
                        .tmp[[
                          .self$statusReportObjects[[.n]][[
                            x@parent
                          ]]@Rchunk@name
                        ]] <- .self$statusReportObjects[[.n]][[x@parent]]@Rchunk
                        .self$statusReportObjects[[.n]][[
                          x@parent
                        ]]@Rchunk <- .tmp
                        .self$statusReportObjects[[.n]][[x@parent]]@Rchunk[[
                          x@name
                        ]] <- x
                        .added <- TRUE
                        break
                      }
                    }
                  }
                }
              } else {
                for (.nn in names(.self$statusReportObjects[[.n]])) {
                  if (is.list(.self$statusReportObjects[[.n]][[.nn]])) {
                    if (
                      x@parent %in%
                        names(.self$statusReportObjects[[.n]][[.nn]])
                    ) {
                      if (
                        is.list(.self$statusReportObjects[[.n]][[.nn]][[
                          x@parent
                        ]])
                      ) {
                        .tmp <- vapply(
                          .self$statusReportObjects[[.n]][[.nn]][[x@parent]],
                          function(.x) .x@name,
                          character(1)
                        )
                        .w <- which(.tmp == x@parent)
                        if (length(.w) > 1) {
                          if (
                            is.null(
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]][[.w[1]]]@Rchunk
                            )
                          ) {
                            .self$statusReportObjects[[.n]][[.nn]][[
                              x@parent
                            ]][[.w[1]]]@Rchunk <- x
                            .added <- TRUE
                            break
                          } else {
                            if (
                              is.list(
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk
                              )
                            ) {
                              if (
                                length(
                                  .self$statusReportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk
                                ) >
                                  0
                              ) {
                                .nnn <- vapply(
                                  .self$statusReportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk,
                                  function(x) x@name,
                                  character(1)
                                )
                                if (x@name %in% .nnn) {
                                  .self$statusReportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk[[match(x@name, .nnn)]] <- x
                                  .added <- TRUE
                                  break
                                } else {
                                  .self$statusReportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                  .added <- TRUE
                                  break
                                }
                              } else {
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            } else {
                              if (
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk@name ==
                                  x@name
                              ) {
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk <- x
                                .added <- TRUE
                                break
                              } else {
                                .tmp <- list()
                                .tmp[[
                                  .self$statusReportObjects[[.n]][[.nn]][[
                                    x@parent
                                  ]][[.w[1]]]@Rchunk@name
                                ]] <- .self$statusReportObjects[[x@parent]][[.w[
                                  1
                                ]]]@Rchunk
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk <- .tmp
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]][[.w[1]]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            }
                          }
                        }
                      } else {
                        if (
                          is.null(
                            .self$statusReportObjects[[.n]][[.nn]][[
                              x@parent
                            ]]@Rchunk
                          )
                        ) {
                          .self$statusReportObjects[[.n]][[.nn]][[
                            x@parent
                          ]]@Rchunk <- x
                          .added <- TRUE
                          break
                        } else {
                          if (
                            is.list(
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk
                            )
                          ) {
                            if (
                              length(
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk
                              ) >
                                0
                            ) {
                              .nnn <- vapply(
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk,
                                function(x) x@name,
                                character(1)
                              )
                              if (x@name %in% .nnn) {
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk[[.nnn[.nnn == x@name]]] <- x
                                .added <- TRUE
                                break
                              } else {
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk[[x@name]] <- x
                                .added <- TRUE
                                break
                              }
                            } else {
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk[[x@name]] <- x
                              .added <- TRUE
                              break
                            }
                          } else {
                            if (
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk@name ==
                                x@name
                            ) {
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk <- x
                              .added <- TRUE
                              break
                            } else {
                              .tmp <- list()
                              .tmp[[
                                .self$statusReportObjects[[.n]][[.nn]][[
                                  x@parent
                                ]]@Rchunk@name
                              ]] <- .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk <- .tmp
                              .self$statusReportObjects[[.n]][[.nn]][[
                                x@parent
                              ]]@Rchunk[[x@name]] <- x
                              .added <- TRUE
                              break
                            }
                          }
                        }
                      }
                    }
                  }
                }
              }
            } else {
              if (.self$statusReportObjects[[.n]]@name == x@parent) {
                if (is.null(.self$statusReportObjects[[.n]]@Rchunk)) {
                  .self$statusReportObjects[[.n]]@Rchunk <- x
                  .added <- TRUE
                  break
                } else {
                  if (is.list(.self$statusReportObjects[[.n]]@Rchunk)) {
                    if (length(.self$statusReportObjects[[.n]]@Rchunk) > 0) {
                      .nn <- vapply(
                        .self$statusReportObjects[[.n]]@Rchunk,
                        function(x) x@name,
                        character(1)
                      )
                      if (x@name %in% .nn) {
                        .self$statusReportObjects[[.n]]@Rchunk[[.nn[
                          .nn == x@name
                        ]]] <- x
                        .added <- TRUE
                        break
                      } else {
                        .self$statusReportObjects[[.n]]@Rchunk[[x@name]] <- x
                        .added <- TRUE
                        break
                      }
                    } else {
                      .self$statusReportObjects[[.n]]@Rchunk[[x@name]] <- x
                      .added <- TRUE
                      break
                    }
                  } else {
                    if (.self$statusReportObjects[[.n]]@Rchunk@name == x@name) {
                      .self$statusReportObjects[[.n]]@Rchunk <- x
                      .added <- TRUE
                      break
                    } else {
                      .tmp <- list()
                      .tmp[[
                        .self$statusReportObjects[[.n]]@Rchunk@name
                      ]] <- .self$statusReportObjects[[.n]]@Rchunk
                      .self$statusReportObjects[[.n]]@Rchunk <- .tmp
                      .self$statusReportObjects[[.n]]@Rchunk[[x@name]] <- x
                      .added <- TRUE
                      break
                    }
                  }
                }
              }
            }
          }
        }
        #----
        # The caller inspects .added to determine whether insertion succeeded.
      }
    },
    # Subset data by deployment-start year.
    #
    # The `year` argument selects deployments using the `Year` field,
    # which is derived from the deployment start date.
    #
    # All associated media, observations, sequences, locations, and
    # taxonomy records are retained without temporal filtering.
    # Consequently, deployments spanning calendar-year boundaries
    # remain intact, including observations recorded in subsequent years.
    #
    # This function returns deployment-start-year subsets rather than
    # strict calendar-year subsets. Other analyses may use observation
    # timestamps directly to define annual records.
    get_data_subset = function(year = 2023) {  
      .w <- which(.self$data$deployments$Year == year)
      if (length(.w) == 0L) {
        stop("No deployments found for year ", toString(year), ".",
             call. = FALSE)
      }
      if (length(.w) > 0) {
        .d <- list()
        .d$deployments <- .self$data$deployments[.w, ]
        .d$media <- .self$data$media[
          .self$data$media$deploymentID %in% .d$deployments$deploymentID,
        ]
        .d$observations <- .self$data$observations[
          .self$data$observations$deploymentID %in% .d$deployments$deploymentID,
        ]
        .d$locations <- .self$data$locations[
          .self$data$locations$locationID %in% .d$deployments$locationID,
        ]
        .d$taxonomy <- .self$data$taxonomy[
          .self$data$taxonomy$scientificName %in%
            .d$observations$scientificName,
        ]
        .d$sequences <- .self$data$sequences[
          .self$data$sequences$deploymentID %in% .d$deployments$deploymentID,
        ]
        attr(.d, "rem_angle_unit") <- .self$setting$rem_angle_unit
        .d
      }
    },
    extractYears = function(update = FALSE) {
      if (update || length(.self$years) == 0) {
        .self$years <- sort(as.numeric(unique(.getYear(
          .self$data$deployments$deployment_interval
        ))))
      }
      #-----
      .self$years
    },
    generateReport = function(
      output_file = "cam_report.html",
      rmd_file = "cam_report.Rmd",
      toc = TRUE
    ) {
      construction <- .report_stage_start("Report module construction")
      on.exit(.report_stage_end(construction, complete = FALSE), add = TRUE)
      .self$recetFigTabNumber()
      render_env <- .make_render_env(.self)

      module_pkgs <- .collect_module_packages(.self$reportObjects)
      pkg_chunk <- .make_package_loader_chunk(
        module_pkgs, core = "knitr", attach_packages = FALSE
      )

      style_block <- .report_css_block()
      logo_block <- .report_logo_block(.self$logoPath)
      toc_value <- tolower(as.character(isTRUE(toc)))

      rmd_template <- glue::glue(
        "
---
title: \"{.self$title}\"
subtitle: \"{.self$subtitle}\"
author:
  - \"{.self$authors}\"
  - \"{.self$institute}\"
date: \"`r format(Sys.Date(), '%B %d, %Y')`\"
output:
  html_document:
    toc: {toc_value}
    toc_float: {toc_value}
    theme: flatly
    highlight: tango
    df_print: paged
    number_sections: true
    self_contained: true
---

{pkg_chunk}

{style_block}

{logo_block}

",
        .envir = environment()
      )
      for (.n in names(.self$reportObjects)) {
        .x <- .self$reportObjects[[.n]]
        if (is.list(.x)) {
          for (.nn in names(.self$reportObjects[[.n]])) {
            .xx <- .self$reportObjects[[.n]][[.nn]]
            if (is.list(.xx)) {
              for (.nnn in names(.self$reportObjects[[.n]][[.nn]])) {
                .xxx <- .self$reportObjects[[.n]][[.nn]][[.nnn]]
                rmd_template <- paste0(
                  rmd_template,
                  '\n\n',
                  .glueTextSection(.xxx, .envir = .self)
                )
              }
            } else {
              rmd_template <- paste0(
                rmd_template,
                '\n\n',
                .glueTextSection(.xx, .envir = .self)
              )
            }
          }
        } else {
          rmd_template <- paste0(
            rmd_template,
            '\n\n',
            .glueTextSection(.x, .envir = .self)
          )
        }
      }

      # Write out the R Markdown file
      cat(rmd_template, file = rmd_file, sep = "\n")
      .report_stage_end(construction)

      # Render the R Markdown file
      # Pass an environment so the R Markdown document sees object fields.
      # One approach: pass the entire object as 'object' in the environment

      if (.report_progress_enabled()) {
        message("Rendering R Markdown report ...")
      }
      out <- .render_report_with_progress(
        input = rmd_file,
        output_file = output_file,
        envir = render_env
      )

      if (.report_progress_enabled()) {
        message("Report generated at: ", normalizePath(out))
      }
      return(invisible(out))
    },
    generateStatusReport = function(
      output_file = "data_status_report.html",
      rmd_file = "data_status_report.Rmd",
      toc = TRUE
    ) {
      construction <- .report_stage_start("Status module construction")
      on.exit(.report_stage_end(construction, complete = FALSE), add = TRUE)
      render_env <- .make_render_env(.self)

      module_pkgs <- .collect_module_packages(.self$statusReportObjects)
      pkg_chunk <- .make_package_loader_chunk(
        module_pkgs, core = "knitr", attach_packages = FALSE
      )

      style_block <- .report_css_block()
      logo_block <- .report_logo_block(.self$logoPath)
      status_title <- paste0("Data Status Report for ", .self$siteName)
      toc_value <- tolower(as.character(isTRUE(toc)))
      #if (length(.self$institute) > 0) sub_title <- .self$institute

      rmd_template <- glue::glue(
        "
---
title: \"{status_title}\"
subtitle: \"{.self$institute}\"
author: \"{.self$authors}\"
date: \"`r format(Sys.Date(), '%B %d, %Y')`\"
output:
  html_document:
    toc: {toc_value}
    toc_float: {toc_value}
    toc_depth: 3
    theme: flatly
    highlight: tango
    df_print: paged
    number_sections: false
    self_contained: true
---

{pkg_chunk}

{style_block}

{logo_block}
",
        .envir = environment()
      )
      for (.n in names(.self$statusReportObjects)) {
        .x <- .self$statusReportObjects[[.n]]
        if (is.list(.x)) {
          for (.nn in names(.self$statusReportObjects[[.n]])) {
            .xx <- .self$statusReportObjects[[.n]][[.nn]]
            if (is.list(.xx)) {
              for (.nnn in names(.self$statusReportObjects[[.n]][[.nn]])) {
                .xxx <- .self$statusReportObjects[[.n]][[.nn]][[.nnn]]
                rmd_template <- paste0(
                  rmd_template,
                  '\n\n',
                  .glueTextSection(.xxx, .envir = .self)
                )
              }
            } else {
              rmd_template <- paste0(
                rmd_template,
                '\n\n',
                .glueTextSection(.xx, .envir = .self)
              )
            }
          }
        } else {
          rmd_template <- paste0(
            rmd_template,
            '\n\n',
            .glueTextSection(.x, .envir = .self)
          )
        }
      }

      # Write out the R Markdown file
      cat(rmd_template, file = rmd_file, sep = "\n")
      .report_stage_end(construction)

      if (.report_progress_enabled()) {
        message("Rendering R Markdown data_status report ...")
      }
      out <- .render_report_with_progress(
        input = rmd_file,
        output_file = output_file,
        envir = render_env
      )

      if (.report_progress_enabled()) {
        message("Data_Status Report generated at: ", normalizePath(out))
      }
      return(invisible(out))
    },

    #---------------------------------------------------------------------------
    # A placeholder for a GUI method, possibly a Shiny app
    #---------------------------------------------------------------------------
    gui = function() {
      # Placeholder for a Shiny or other GUI
      message("Launching GUI ...")
      # ...
    }
  )
)
#-------------------
