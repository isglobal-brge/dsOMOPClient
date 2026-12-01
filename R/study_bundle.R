# Bundles contain declarations only. JSON is parsed as data; no R source or RDS
# is evaluated. Integrity is separate from compatibility and from authenticity.
.studyHash <- function(text) paste(openssl::sha256(charToRaw(enc2utf8(text))))

.studyNames <- function(x, field) {
  if (!is.list(x) || is.object(x) || length(x) && (is.null(names(x)) ||
      anyNA(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x))))
    stop(field, " must be a named list with unique, nonempty names.", call. = FALSE)
}

.studyLiteral <- function(x) {
  if (is.environment(x) || is.function(x) || is.language(x) ||
      is.data.frame(x) || typeof(x) %in% c("externalptr", "weakref") ||
      inherits(x, c("dsomop_result", "DSConnection", "dsomop_cohort_handle",
                    "omop.table", "connection")))
    stop("Study bundles accept declarations and public parameters, not results, tables, connections or executable R.", call. = FALSE)
  if (is.list(x)) for (value in x) .studyLiteral(value)
  invisible(NULL)
}

.studyParameterEncode <- function(x) {
  .studyLiteral(x)
  if (.v2_is_tagged(x)) return(list(type = "declaration", value = .v2_plain_value(x)))
  if (inherits(x, "Date")) {
    if (anyNA(x) || any(!is.finite(as.numeric(x))))
      stop("Study date parameters must be finite dates.", call. = FALSE)
    return(list(type = "Date", value = unname(as.list(as.character(x))), names = names(x)))
  }
  if (is.object(x)) stop("Unsupported study parameter class.", call. = FALSE)
  if (is.null(x)) return(list(type = "NULL"))
  if (is.list(x)) return(list(type = "list", value = unname(lapply(x, .studyParameterEncode)), names = names(x)))
  if (!typeof(x) %in% c("character", "logical", "integer", "double") || anyNA(x) ||
      is.numeric(x) && any(!is.finite(x))) stop("Study parameters must be finite JSON values or recipe declarations.", call. = FALSE)
  list(type = typeof(x), value = unname(as.list(x)), names = names(x))
}

.studyParameterDecode <- function(x) {
  if (!is.list(x) || !is.character(x$type) || length(x$type) != 1L)
    stop("Invalid study parameter encoding.", call. = FALSE)
  value <- switch(x$type,
    "NULL" = NULL, declaration = .v2_restore(x$value),
    Date = as.Date(unlist(x$value, use.names = FALSE)),
    list = lapply(x$value, .studyParameterDecode),
    character = as.character(unlist(x$value, use.names = FALSE)),
    logical = as.logical(unlist(x$value, use.names = FALSE)),
    integer = as.integer(unlist(x$value, use.names = FALSE)),
    double = as.double(unlist(x$value, use.names = FALSE)),
    stop("Unknown study parameter encoding.", call. = FALSE))
  if (!is.null(x$names)) names(value) <- unlist(x$names, use.names = FALSE)
  value
}

.studyPlanDigest <- function(recipe) {
  params <- recipe_params(recipe)
  if (any(vapply(params, function(x) is.null(x$default), logical(1)))) return(NULL)
  .planNormalizedDigest(recipe_to_plan(recipe, version = 2L))$sha256
}

.studyRecipeRecord <- function(recipe) {
  if (!inherits(recipe, "omop_recipe")) stop("Every study recipe/template must be an omop_recipe.", call. = FALSE)
  .studyLiteral(recipe)
  json <- recipe_export_json(recipe)
  # Verify the exported definition now, so a save cannot create an unloadable
  # archive and claim that its semantic digest was checked.
  restored <- .recipe_from_plain(jsonlite::fromJSON(json, simplifyVector = FALSE))
  digest <- .studyPlanDigest(recipe)
  if (!identical(digest, .studyPlanDigest(restored)))
    stop("Recipe JSON round trip changed its plan digest; bundle was not saved.", call. = FALSE)
  list(json = json, sha256 = .studyHash(json), plan_sha256 = digest)
}

#' Keep a study's recipes, templates and parameters together
#'
#' Bundles are local JSON files containing ordinary recipe declarations,
#' customised library templates and explicitly supplied public parameters.
#' They never connect to a server or collect results, patient rows or session
#' credentials. Treat free text and supplied parameter values as study material
#' that will be visible to anyone receiving the file.
#'
#' Loading checks the file and individual recipe SHA-256 digests, the bundle
#' format, client version, available library versions/definition checksums, and
#' the recompiled plan digest of each fully bound recipe. Unbound templates
#' retain their parameters and have an artifact digest only. Version mismatches
#' stop by default; \code{version_check = "warn"} permits explicit inspection
#' with another installed version, but never bypasses integrity checks.
#' Checksums detect corruption, not a malicious author who recomputes them.
#' No code is sourced and no recipe is executed on load.
#'
#' @param recipes Named list of study recipes, possibly still parameterised.
#' @param templates Named list of customised or unbound recipe templates.
#' @param parameters Named list of public study settings. Base vectors, lists,
#'   Dates and language-2 declarations are supported; data frames are not.
#' @param name Optional study label.
#' @param bundle A bundle returned by \code{recipe_study_bundle()} or load.
#' @param file A local JSON file path.
#' @param version_check How to handle installed version/definition mismatches:
#'   \code{"error"} (default) or \code{"warn"}.
#' @return Constructor/load: an \code{omop_study_bundle} with \code{recipes},
#'   \code{templates}, \code{parameters} and \code{manifest}. Save: file invisibly.
#' @examples
#' template <- recipe_library_instantiate("demographics.baseline")
#' r <- recipe_bind(template, index = omop_event("visit_occurrence", 9201))
#' study <- recipe_study_bundle(list(baseline = r), list(baseline = template),
#'   parameters = list(index_concept = 9201L), name = "Baseline study")
#' path <- tempfile(fileext = ".json")
#' recipe_study_save(study, path)
#' restored <- recipe_study_load(path)
#' unlink(path)
#' @export
recipe_study_bundle <- function(recipes = list(), templates = list(),
                                parameters = list(), name = NULL) {
  .studyNames(recipes, "recipes"); .studyNames(templates, "templates")
  .studyNames(parameters, "parameters")
  if (!is.null(name)) .library_string(name, "study name")
  payload <- list(format = "dsomop-study-1", client_version = as.character(utils::packageVersion("dsOMOPClient")),
    name = name, recipes = lapply(recipes, .studyRecipeRecord),
    templates = lapply(templates, .studyRecipeRecord), parameters = .studyParameterEncode(parameters))
  structure(list(name = name, recipes = recipes, templates = templates, parameters = parameters,
    manifest = payload), class = "omop_study_bundle")
}

#' @rdname recipe_study_bundle
#' @export
recipe_study_save <- function(bundle, file) {
  if (!inherits(bundle, "omop_study_bundle")) stop("Supply a study bundle.", call. = FALSE)
  .library_string(file, "file")
  # Refresh digests after deliberate edits to the in-memory study.
  payload <- recipe_study_bundle(bundle$recipes, bundle$templates, bundle$parameters, bundle$name)$manifest
  json <- .ds_json_lossless(payload)
  envelope <- list(format = "dsomop-study-envelope-1", sha256 = .studyHash(json), payload = json)
  writeLines(.ds_json_lossless(envelope), file, useBytes = TRUE)
  invisible(file)
}

#' @rdname recipe_study_bundle
#' @export
recipe_study_load <- function(file, version_check = c("error", "warn")) {
  version_check <- match.arg(version_check)
  .library_string(file, "file")
  fail <- function(message) stop("Study bundle: ", message, call. = FALSE)
  mismatch <- function(message) {
    message <- paste0("Study bundle version mismatch: ", message,
      ". Use the recorded package/template version, or version_check = 'warn' to inspect.")
    if (version_check == "error") stop(message, call. = FALSE) else warning(message, call. = FALSE)
  }
  envelope <- jsonlite::fromJSON(paste(readLines(file, warn = FALSE), collapse = "\n"), simplifyVector = FALSE)
  if (!identical(envelope$format, "dsomop-study-envelope-1")) fail("unsupported envelope version.")
  if (!is.character(envelope$payload) || length(envelope$payload) != 1L ||
      !identical(envelope$sha256, .studyHash(envelope$payload))) fail("payload digest mismatch; file may be damaged or edited.")
  payload <- jsonlite::fromJSON(envelope$payload, simplifyVector = FALSE)
  if (!identical(payload$format, "dsomop-study-1")) fail("unsupported format version.")
  current <- as.character(utils::packageVersion("dsOMOPClient"))
  if (!identical(payload$client_version, current)) mismatch(paste("client", payload$client_version, "recorded;", current, "installed"))
  restore <- function(record) {
    if (!is.character(record$json) || length(record$json) != 1L ||
        !identical(record$sha256, .studyHash(record$json))) fail("recipe digest mismatch.")
    recipe <- .recipe_from_plain(jsonlite::fromJSON(record$json, simplifyVector = FALSE))
    for (entry in recipe$meta$recipe_library) {
      installed <- tryCatch(recipe_library_instantiate(entry$id, entry$template_version), error = function(e) NULL)
      if (is.null(installed)) mismatch(paste("library", entry$id, entry$template_version, "is not installed"))
      else if (!identical(entry$definition_checksum, installed$meta$recipe_library[[1L]]$definition_checksum))
        mismatch(paste("library definition checksum for", entry$id, entry$template_version))
    }
    if (!identical(record$plan_sha256, .studyPlanDigest(recipe))) fail("recompiled plan digest mismatch; use the recorded implementation.")
    recipe
  }
  .studyNames(payload$recipes, "recipes"); .studyNames(payload$templates, "templates")
  recipes <- lapply(payload$recipes, restore); templates <- lapply(payload$templates, restore)
  parameters <- .studyParameterDecode(payload$parameters)
  .studyNames(parameters, "parameters")
  structure(list(name = payload$name, recipes = recipes, templates = templates,
    parameters = parameters, manifest = payload), class = "omop_study_bundle")
}

#' @export
print.omop_study_bundle <- function(x, ...) {
  cat(x$name %||% "Study bundle", ": ", length(x$recipes), " recipe(s), ",
      length(x$templates), " template(s).\n", sep = "")
  cat("Use $recipes, $templates and $parameters to inspect or continue the study.\n")
  invisible(x)
}
