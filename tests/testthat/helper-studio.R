# Fake only the exported calls. Keep their real signatures so argument mapping
# (including datasources/type) is exercised by shiny::testServer().
.st_public <- function(names, value = NULL, env = parent.frame()) {
  calls <- new.env(parent = emptyenv())
  calls$log <- list()
  calls$value <- value
  bindings <- stats::setNames(lapply(names, function(name) {
    api_name <- name
    real <- getExportedValue("dsOMOPClient", name)
    fake <- function() {
      supplied <- as.list(match.call())[-1L]
      args <- lapply(names(supplied), get, envir = environment(), inherits = FALSE)
      names(args) <- names(supplied)
      calls$log[[length(calls$log) + 1L]] <- list(name = api_name, args = args)
      if (inherits(calls$value, "error")) stop(calls$value)
      calls$value
    }
    formals(fake) <- formals(real)
    fake
  }), names)
  do.call(testthat::local_mocked_bindings, c(bindings, list(.package = "dsOMOPClient", .env = env)))
  calls
}

.st_result <- function() {
  # Include an unavailable site and a pooled unknown field. No local summation
  # could recover the missing denominator or turn it into zero.
  dsomop_result(list(a = data.frame(concept_id = factor("201826"),
    concept_name = "Example", n = 15, n_persons = NA_real_)),
    pooled = data.frame(concept_id = factor("201826"), concept_name = "Example",
      n = 15, n_persons = NA_real_), meta = list(type = "both", warnings = "b: unavailable"))
}

.st_state <- function() .studio_state(list(a = "fake-a", b = "fake-b"), "studio_test")
.st_html <- function(x) as.character(shiny::tagList(x))
