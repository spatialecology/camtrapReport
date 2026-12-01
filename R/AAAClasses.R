# Class definitions used by camtrapReport
# Licence: MIT
#--------

#' camReport classes
#'
#' Class definitions used by camtrapReport to store camera-trap data, report
#' metadata, report sections, and intermediate report objects.
#'
#' @section camReport class:
#' The `camReport` class is the main object class used by camtrapReport. Objects
#' of this class are usually created with [camData()]. A `camReport` object
#' stores the camera-trap dataset, report metadata, processed summaries, report
#' modules, status-report modules, and settings used for report generation.
#'
#' The internal `camR` object is the low-level Reference Class generator for
#' advanced use. Calling `camR$new()` creates an unprepared container; it does
#' not import data or run the setup and data-status checks performed by
#' [camData()]. Use [camData()] for the normal reporting workflow.
#'
#' @section Main fields:
#' Important fields in a `camReport` object include:
#'
#' * `data`: A list containing the camera-trap data tables, including
#'   observations, deployments, media, locations, sequences, and taxonomy.
#' * `habitat`: Optional habitat information linked to camera locations.
#' * `study_area`: Optional spatial object or path describing the study area.
#' * `siteName`: Name of the study site.
#' * `title`: Title used in the generated report.
#' * `subtitle`: Subtitle used in the generated report.
#' * `authors`: Author or contributor text used in the generated report.
#' * `institute`: Institute or organisation text used in the generated report.
#' * `description`: Study-area or project description used in the generated
#'   report.
#' * `years`: Years included in the report summaries.
#' * `group_definition`: Definitions of species or observation groups used in
#'   the report.
#' * `setting`: Report settings, including selected focus groups,
#'   `rem_parameter_scope` (`"pooled"` or `"annual"`), `rem_reps`, `rem_seed`,
#'   and `map_basemap` (`"offline"`, `"cartodb"`, `"esri"`, or
#'   `"openstreetmap"`, the default). For noncommercial research reports, the
#'   OpenStreetMap mode tries OpenStreetMap Standard, OpenStreetMap Germany,
#'   and OpenTopoMap in that order, then a neutral background if all fail.
#'   There is no additional eligibility setting. The services' usage terms
#'   and visible attributions still apply; no online service guarantees
#'   availability. Local `file://` reports skip Standard because they cannot
#'   send its required web Referer, and start with Germany. Serve the report
#'   over HTTP(S) to try Standard first. No header is fabricated.
#'   `"offline"` makes no tile requests. Existing explicit CARTO and Esri
#'   settings remain subject to their operators' applicable terms.
#'   Bundled report modules select their REM scope explicitly; the standard
#'   profile is pooled and the EOW profile is annual.
#' * `data_status`: Data-status summaries generated from the input dataset.
#' * `reportObjectElements`: Report modules and related objects used to generate
#'   the ecological report.
#' * `statusReportObjects`: Objects used to generate the data-status report.
#'
#' @section REM random seeds:
#' Numeric REM seeds retain scoped, reproducible seeding (default 42) and restore
#' the caller's RNG state. To opt out, pass `seed = "none"` to `get_REM()`,
#' `fit_REM()` or `prepare_REM()`. `seed = NULL` still selects the configured seed.
#' For report workflows set `object$setting$rem_seed <- "none"` (pooled) or
#' `object$setting$eow_rem_seed <- "none"` (EOW annual). Unseeded calculations use
#' and advance the ordinary R RNG stream; users may call `set.seed()` themselves.
#' Seeded and unseeded caches are separate. Unseeded cached results and shared
#' intermediate models are reused, not redrawn on every call. Source changes
#' retain the existing cache invalidation behaviour. To obtain entirely fresh
#' estimates, create a new analytical object with `camData(..., update = TRUE)`.
#' Unseeded output records `NA_integer_` in `remSeed`. Existing numeric-seed
#' cache keys and results are unchanged. Reopen older saved objects through
#' `camData(..., cache_file = ...)` to refresh package methods before opting out.
#'
#' @section Time zones and year boundaries:
#' Imported timestamps without an explicit offset are parsed as UTC. Setup uses
#' UTC only if no explicit, existing or data-provided time-zone setting is
#' available. A call such as `cm$setup(tz = "UTC")` does not reparse or shift
#' stored timestamps; existing cached settings are otherwise preserved.
#'
#' Deployment subsets use the deployment's start year, including linked records
#' after New Year. A year with no matching deployments raises an explicit error.
#' Some annual summaries instead group observations by timestamp calendar year.
#' These conventions may differ for deployments spanning New Year; the package
#' does not automatically split effort or reallocate observations at the
#' boundary.
#' Review those cases before comparing annual results.
#'
#' @section Supporting classes:
#' camtrapReport also defines supporting classes and class unions used
#' internally, including `camInfo`, `.Rchunk`, `.textSection`,
#' `characterORnull`, `characterORlist`, `characterORlistORnull`,
#' `listORnull`, and `data.frameORnull`.
#'
#' @name camReport-classes
#' @aliases camReport camReport-class camR camInfo-class
#' @aliases characterORnull-class characterORlist-class
#' @aliases characterORlistORnull-class listORnull-class data.frameORnull-class
#' @aliases .Rchunk-class .textSection-class
#' @aliases reportProfile-class
#' @aliases show,camReport-method show,camInfo-method
#' @docType class
#' @exportClass reportProfile
#' @return This is a documentation-only topic and does not return a value.
#' @seealso [camData()], [report()], [status()], [info()], [reportSection()]
#'
#' @examples
#' # Inspect the formal definition of the main report class.
#' methods::getClass("camReport")
#'
#' # Check whether the class is registered.
#' methods::isClass("camReport")
NULL

#setOldClass("ctdp")
setOldClass("camInfo")
#setOldClass("difftime")

setClassUnion("characterORnull", c("character", "NULL"))
setClassUnion("characterORlist", c("character", "list"))
setClassUnion("characterORlistORnull", c("character", "list", "NULL"))
setClassUnion("listORnull", c("list", "NULL"))
#setClassUnion("numericORdifftime", c("numeric","difftime"))
setClassUnion("data.frameORnull", c("data.frame", "NULL"))

#-------
setClass(
  '.Rchunk',
  representation(
    parent = 'characterORnull',
    name = 'characterORnull',
    setting = 'characterORnull',
    packages = 'characterORnull',
    code = 'character'
  )
)
#----------

setClassUnion(".RchunkORlistORnull", c(".Rchunk", "list", "NULL"))


setClass(
  '.textSection',
  representation(
    parent = 'characterORnull',
    name = 'character',
    title = 'character',
    headLevel = 'numeric',
    txt = 'characterORlistORnull',
    id = 'numeric',
    Rchunk = '.RchunkORlistORnull'
  )
)
# In the txt slot, a list can contain either character text or .Rchunk objects.

# A profile stores ordered module selections for the ecological and data-status
# reports. Each data frame has the columns source, module, and parent. A missing
# parent means that the parent declared in the module YAML is retained.
setClass(
  "reportProfile",
  slots = c(
    name = "character",
    description = "character",
    report = "data.frame",
    status = "data.frame"
  ),
  validity = function(object) {
    if (length(object@name) != 1L || is.na(object@name) ||
        !nzchar(trimws(object@name))) {
      return("'name' must be one non-empty character string")
    }

    required <- c("source", "module", "parent")
    for (slot_name in c("report", "status")) {
      entries <- methods::slot(object, slot_name)
      if (!identical(names(entries), required)) {
        return(paste0(
          "'", slot_name, "' must contain columns: ",
          toString(required)
        ))
      }
      if (nrow(entries) > 0L &&
          !all(entries$source %in% c("report", "status"))) {
        return("profile module sources must be 'report' or 'status'")
      }
      if (anyNA(entries$module) || !all(nzchar(entries$module))) {
        return("profile module names must be non-empty")
      }
      key <- paste(entries$source, entries$module, sep = "::")
      if (anyDuplicated(key)) {
        return(paste0("duplicate modules in the profile's ", slot_name))
      }
    }

    TRUE
  }
)
