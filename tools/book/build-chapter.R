# Maintainer-only: knit one source against the local server and render its output.
# Run from the package root; no whole-site build is performed.
args <- commandArgs(TRUE)
if (length(args) != 2L) stop("Usage: Rscript tools/book/build-chapter.R CHAPTER RENDER_DIR")
chapter <- sub("[.]Rmd([.]orig)?$", "", basename(args[[1L]]))
input <- file.path("vignettes", paste0(chapter, ".Rmd.orig"))
output <- sub("[.]orig$", "", input)
stopifnot(file.exists(input))
render_dir <- normalizePath(args[[2L]], mustWork = TRUE)
state <- tempfile("book-state-")
dir.create(state, mode = "0700")
Sys.setenv(DSOMOP_STATE_DIR = state, DSOMOP_TEST_ALLOW_EPHEMERAL_STATE = "1")
options(dsstaging.base_dir = state, width = 90, crayon.enabled = FALSE)
# This root belongs only to a public synthetic fixture. No privacy policy changes.
options(dsomop.dp.noise_root = paste(rep("4b", 32), collapse = ""))
knitr::opts_knit$set(root.dir = getwd())
knitr::opts_chunk$set(message = FALSE, error = FALSE, collapse = FALSE)
env <- new.env(parent = globalenv())
tryCatch({
  knitr::knit(input, output = output, envir = env, quiet = FALSE)
  file.copy("vignettes/book-files", render_dir, recursive = TRUE, overwrite = TRUE)
  rmarkdown::render(output, output_dir = render_dir, quiet = TRUE,
    envir = new.env(parent = globalenv()))
  cat("KNIT_AND_RENDER_OK", chapter, "\n")
}, finally = {
  if (exists("book_disconnect", envir = env, inherits = FALSE)) env$book_disconnect()
  unlink(state, recursive = TRUE)
})
