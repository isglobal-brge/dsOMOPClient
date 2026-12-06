# Maintainer-only: knit one source against the local server and render its output.
# Run from the package root; no whole-site build is performed.
args <- commandArgs(TRUE)
if (!length(args) %in% c(2L, 3L)) stop("Usage: Rscript tools/book/build-chapter.R CHAPTER RENDER_DIR [commands-only]")
chapter <- sub("[.]Rmd([.]orig)?$", "", basename(args[[1L]]))
package_root <- getwd()
input <- file.path(package_root, "vignettes", paste0(chapter, ".Rmd.orig"))
output <- sub("[.]orig$", "", input)
stopifnot(file.exists(input))
if (length(args) == 3L && identical(args[[3L]], "commands-only")) {
  lines <- readLines(input, warn = FALSE)
  chunk <- grepl("^```\\{r", lines)
  lines[chunk] <- sub("\\}$", ", eval=FALSE}",
    gsub(",? *eval *= *(TRUE|FALSE)", "", lines[chunk]))
  source <- tempfile(fileext = ".Rmd")
  writeLines(lines, source)
  knitr::knit(source, output = output, envir = new.env(), quiet = TRUE)
  unlink(source)
  quit(status = 0L)
}
render_dir <- normalizePath(args[[2L]], mustWork = TRUE)
state <- tempfile("book-state-")
work <- tempfile("book-work-")
dir.create(state, mode = "0700")
dir.create(work, mode = "0700")
# Study files belong to this build, so repeated builds cannot pick up old output.
stopifnot(file.symlink(file.path(package_root, "tools"), file.path(work, "tools")),
  file.symlink(file.path(package_root, "vignettes"), file.path(work, "vignettes")))
Sys.setenv(DSOMOP_STATE_DIR = state, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1")
options(dsstaging.base_dir = state, width = 90, crayon.enabled = FALSE)
# This root belongs only to a public synthetic fixture. No privacy policy changes.
knitr::opts_knit$set(root.dir = work)
knitr::opts_chunk$set(message = FALSE, error = FALSE, collapse = FALSE, comment = "#>")
env <- new.env(parent = globalenv())
tryCatch({
  knitr::knit(input, output = output, envir = env, quiet = FALSE)
  lines <- sub("[ \t]+$", "", readLines(output, warn = FALSE))
  while (length(lines) && !nzchar(tail(lines, 1L))) lines <- head(lines, -1L)
  writeLines(lines, output, useBytes = TRUE)
  file.copy(file.path(package_root, "vignettes/book-files"), render_dir,
    recursive = TRUE, overwrite = TRUE)
  rmarkdown::render(output, output_dir = render_dir, quiet = TRUE,
    envir = new.env(parent = globalenv()))
  cat("KNIT_AND_RENDER_OK", chapter, "\n")
}, finally = {
  if (exists(".book_connection_state", envir = env, inherits = FALSE)) {
    for (session in setdiff(ls(env$.book_connection_state), "practice"))
      env$book_disconnect(session)
  }
  # Remove directory links themselves before cleaning this build's own files.
  unlink(file.path(work, c("tools", "vignettes")))
  unlink(work, recursive = TRUE)
  unlink(state, recursive = TRUE)
})
