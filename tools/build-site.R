# Build the maintained site; keep historical NEWS in the changelog only.
if (!requireNamespace("pkgdown", quietly = TRUE)) stop("pkgdown is required")
if (!"--search-only" %in% commandArgs(TRUE)) {
  pkgdown::clean_site()
  pkgdown::build_site(new_process = FALSE, install = FALSE, lazy = TRUE)
}
writeLines(character(), file.path("docs", ".nojekyll"))
pkgdown::build_search()
path <- file.path("docs", "search.json")
index <- jsonlite::fromJSON(path, simplifyVector = FALSE)
version <- read.dcf("DESCRIPTION")[1L, "Version"]
version_ids <- c(paste0("dsomopclient-", gsub(".", "", version, fixed = TRUE)),
                 gsub(".", "-", version, fixed = TRUE))
keep <- vapply(index, function(entry) {
  if (!is.character(entry$path) || length(entry$path) != 1L) return(FALSE)
  !grepl("/news/", entry$path, fixed = TRUE) ||
    any(vapply(version_ids, function(id) isTRUE(grepl(id, entry$id, fixed = TRUE)), logical(1)))
}, logical(1))
jsonlite::write_json(index[keep], path, auto_unbox = TRUE, pretty = FALSE)
# Generated captures sometimes leave spaces after empty output prompts.
for (file in list.files("docs", pattern = "[.](html|md)$", recursive = TRUE,
                       full.names = TRUE)) {
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  trimmed <- sub("[[:blank:]]+$", "", lines)
  while (length(trimmed) && !nzchar(tail(trimmed, 1L))) trimmed <- head(trimmed, -1L)
  if (!identical(lines, trimmed)) writeLines(trimmed, file, useBytes = TRUE)
}
