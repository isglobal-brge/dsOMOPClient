# Public OHDSI declarations only: these helpers never read a CDM or execute SQL.
.interop_ids <- function(x, field = "cohort_ids", empty = FALSE) {
  if (is.list(x) && !is.object(x)) x <- unlist(x, use.names = FALSE)
  if (is.character(x) && !anyNA(x) && all(grepl("^[0-9]+$", x)))
    x <- suppressWarnings(as.numeric(x))
  if (!is.numeric(x) || is.object(x) || anyNA(x) || any(!is.finite(x)) ||
      any(x != floor(x) | x <= 0 | x > .Machine$integer.max) ||
      (!empty && !length(x)) || anyDuplicated(x))
    stop(field, " must contain unique positive integer IDs.", call. = FALSE)
  as.integer(x)
}

.interop_prefix <- function(prefix) {
  if (!is.character(prefix) || length(prefix) != 1L || is.na(prefix) ||
      !grepl("^[A-Za-z][A-Za-z0-9_]{0,39}$", prefix))
    stop("prefix must be a letter followed by at most 39 letters, digits or underscores.", call. = FALSE)
  prefix
}

.interop_file_sha256 <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con))
  unclass(as.character(openssl::sha256(con)))
}

.interop_cohort_recipe <- function(populations) {
  outputs <- lapply(populations, function(pop) omop_output(
    pop$id, rows = pop$id, format = "membership", grain = "episode"))
  omop_recipe(populations = populations, outputs = outputs,
              publish = vapply(outputs, `[[`, character(1), "name"))
}

#' Load OHDSI PhenotypeLibrary definitions as a recipe
#'
#' Reads cohort definitions by their stable PhenotypeLibrary IDs and passes every
#' definition through \code{recipe_import_circe()}. The returned recipe has one
#' membership output per cohort. Loading is local and does not execute a study.
#'
#' With \code{source = NULL}, the installed PhenotypeLibrary package supplies
#' \code{Cohorts.csv} and \code{cohorts/<id>.json}; its R code and SQL are not run.
#' Alternatively, supply a pinned local directory containing \code{<id>.json}
#' and \code{manifest.json}. The manifest must name repository
#' \code{OHDSI/PhenotypeLibrary}, a full 40-character commit, a
#' \code{package_version}, and a \code{fixtures} array containing \code{id},
#' \code{name}, and the file's \code{sha256} for each definition. File hashes are
#' checked before import. Hashes provide integrity, not source authentication.
#'
#' SQL-only definitions and unsupported Circe clauses produce explicit errors;
#' no definition is weakened. Install PhenotypeLibrary to access its complete
#' catalogue, or use a pinned directory for reproducible offline studies.
#' Source version, commit where available, and definition hashes are retained in
#' \code{recipe$meta$phenotype_library}.
#'
#' @param cohort_ids One or more positive PhenotypeLibrary cohort IDs.
#' @param source NULL for the installed package, or a pinned local directory.
#' @param prefix Prefix for population and output names; defaults to \code{pl}.
#' @return An editable \code{omop_recipe}. Cohort 304 has output \code{pl_304}.
#' @seealso \code{\link{recipe_import_circe}}, \code{\link{recipe_execute}}
#' @examples
#' \dontrun{
#' recipe <- recipe_load_phenotype(304)
#' recipe_execute(recipe)
#' }
#' @export
recipe_load_phenotype <- function(cohort_ids, source = NULL, prefix = "pl") {
  ids <- .interop_ids(cohort_ids)
  prefix <- .interop_prefix(prefix)
  if (is.null(source)) {
    root <- system.file(package = "PhenotypeLibrary")
    if (!nzchar(root)) stop("PhenotypeLibrary is not installed. Install it or supply source as a pinned local directory.", call. = FALSE)
    catalog <- utils::read.csv(file.path(root, "Cohorts.csv"),
                              stringsAsFactors = FALSE, check.names = FALSE)
    if (!all(c("cohortId", "cohortName") %in% names(catalog)))
      stop("Installed PhenotypeLibrary has no compatible Cohorts.csv.", call. = FALSE)
    positions <- match(ids, catalog$cohortId)
    if (anyNA(positions)) stop("PhenotypeLibrary cohort ID not found: ",
      paste(ids[is.na(positions)], collapse = ", "), ".", call. = FALSE)
    records <- lapply(seq_along(ids), function(i) {
      list(id = ids[[i]], name = catalog$cohortName[[positions[[i]]]],
           file = file.path(root, "cohorts", paste0(ids[[i]], ".json")))
    })
    provenance <- list(repository = "OHDSI/PhenotypeLibrary",
      package_version = as.character(utils::packageVersion("PhenotypeLibrary")),
      source = "installed", commit = NULL)
  } else {
    if (!is.character(source) || length(source) != 1L || is.na(source) || !dir.exists(source))
      stop("source must be an existing pinned PhenotypeLibrary directory.", call. = FALSE)
    manifest_path <- file.path(source, "manifest.json")
    if (!file.exists(manifest_path)) stop("Pinned PhenotypeLibrary source requires manifest.json.", call. = FALSE)
    manifest <- .ohdsi_read_definition(manifest_path)
    if (!identical(manifest$repository, "OHDSI/PhenotypeLibrary") ||
        !is.character(manifest$commit) || length(manifest$commit) != 1L ||
        !grepl("^[0-9a-f]{40}$", manifest$commit) ||
        !is.character(manifest$package_version) || length(manifest$package_version) != 1L ||
        !nzchar(manifest$package_version) || !is.list(manifest$fixtures))
      stop("Pinned PhenotypeLibrary manifest needs repository, full commit, package_version and fixtures.", call. = FALSE)
    available <- vapply(manifest$fixtures, function(x) as.character(
      .interop_ids(x$id, "manifest fixture id")), character(1))
    if (anyDuplicated(available)) stop("Duplicate cohort IDs in PhenotypeLibrary manifest.", call. = FALSE)
    positions <- match(as.character(ids), available)
    if (anyNA(positions)) stop("PhenotypeLibrary cohort ID not found in pinned source: ",
      paste(ids[is.na(positions)], collapse = ", "), ".", call. = FALSE)
    records <- lapply(seq_along(ids), function(i) {
      record <- manifest$fixtures[[positions[[i]]]]
      if (!is.character(record$sha256) || length(record$sha256) != 1L ||
          !grepl("^[0-9a-f]{64}$", record$sha256) ||
          !is.character(record$name) || length(record$name) != 1L || is.na(record$name))
        stop("Pinned PhenotypeLibrary fixtures need a name and SHA-256 digest.", call. = FALSE)
      list(id = ids[[i]], name = record$name, sha256 = record$sha256,
           file = file.path(source, paste0(ids[[i]], ".json")))
    })
    provenance <- list(repository = manifest$repository,
      package_version = manifest$package_version, commit = manifest$commit,
      source = "pinned_directory")
  }
  populations <- vector("list", length(records))
  definitions <- vector("list", length(records))
  for (i in seq_along(records)) {
    record <- records[[i]]
    if (!file.exists(record$file) || file.info(record$file)$size == 0)
      stop("PhenotypeLibrary cohort ", record$id,
           " has no Circe JSON; SQL-only definitions cannot be imported.", call. = FALSE)
    digest <- .interop_file_sha256(record$file)
    if (!is.null(record$sha256) && !identical(digest, record$sha256))
      stop("PhenotypeLibrary cohort ", record$id, " SHA-256 mismatch.", call. = FALSE)
    populations[[i]] <- tryCatch(recipe_import_circe(record$file,
      id = paste0(prefix, "_", record$id), label = record$name,
      origin = list(uri = paste0("https://github.com/OHDSI/PhenotypeLibrary/blob/",
        provenance$commit %||% "main", "/inst/cohorts/", record$id, ".json"),
        phenotype_id = as.character(record$id), release = provenance$package_version)), error = function(e) {
        stop("PhenotypeLibrary cohort ", record$id, ": ", conditionMessage(e), call. = FALSE)
      })
    definitions[[i]] <- list(cohort_id = record$id, name = record$name, sha256 = digest)
  }
  recipe <- .interop_cohort_recipe(populations)
  recipe$meta$phenotype_library <- c(provenance, list(definitions = definitions))
  recipe
}
