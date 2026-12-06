test_that("all typed summaries use centre releases across two and three sites", {
  for (p in c("DSLite", "DSI", "dsOMOP")) skip_if_not_installed(p)
  login <- DSI::newDSLoginBuilder()
  objects <- character()
  for (site in c("A", "B", "C", "Empty")) {
    people <- switch(site, A = 40L, B = 60L, C = 2L, Empty = 0L)
    x <- data.frame(person_id = rep(seq_len(people), each = 2L),
      value = rep(seq_len(people) + if (site == "B") 4 else 0, each = 2L),
      category = rep(rep(c("yes", "no"), length.out = people), each = 2L))
    # Trusted server fixture construction; only the aggregate method is exposed.
    key <- as.raw(openssl::sha256(charToRaw(paste0("typed-fixture-", site))))
    x <- dsOMOP:::.pseudonymizeIdentifiers(x, key, pseudonymization = list(
      available = TRUE, contract_version = 1L, provider = "scoped",
      key_id = dsOMOP:::.personKeyId(key), epoch = 1L))
    class(x) <- c("omop.table", "data.frame")
    config <- DSLite::defaultDSConfiguration(include = "dsOMOP")
    config$Options[["nfilter.tab"]] <- config$Options[["nfilter.subset"]] <- "3"
    config$Options[["datashield.seed"]] <- "7231"
    name <- paste0("typed_summary_site_", site)
    assign(name, DSLite::newDSLiteServer(tables = list(fixture = x), config = config), globalenv())
    objects <- c(objects, name)
    login$append(server = site, url = name, driver = "DSLiteDriver")
  }
  withr::defer(rm(list = objects, envir = globalenv()))
  conns <- DSI::datashield.login(login$build(), assign = FALSE)
  withr::defer(DSI::datashield.logout(conns))
  DSI::datashield.assign.table(conns, symbol = "Private", table = "fixture")
  specs <- list(
    count = omop_summary("count"), record_count = omop_summary("record_count"),
    categorical_histogram = omop_summary("categorical_histogram", "category", levels = c("yes", "no")),
    numeric_histogram = omop_summary("numeric_histogram", "value", breaks = c(0, 20, 40, 65)),
    distinct = omop_summary("distinct", "category"), mean = omop_summary("mean", "value"),
    quantiles = omop_summary("quantiles", "value"),
    range = omop_summary("range", "value"),
    binary_rate = omop_summary("binary_rate", "category", positive = "yes"))
  for (method in c("deterministic", "probabilistic"))
    specs[[paste0("numeric_histogram_", method)]] <- omop_summary("numeric_histogram",
      "value", bins = 2L, method = method)
  for (id in names(specs)) {
    run <- function(type, sites) ds.omop.table.summary("Private", specs[[id]],
      datasources = conns[sites], type = type)
    split <- run("split", c("A", "B"))
    expect_true(all(vapply(split$per_site, function(d) nrow(d) > 0L, logical(1))), info = id)
    both <- run("both", c("A", "B"))
    for (type in c("combine", "both")) {
      if (id == "distinct" && type == "combine") {
        expect_error(run(type, c("A", "B")), "Distinct counts are site-local")
      } else {
        out <- if (type == "both") both else run(type, c("A", "B"))
        if (id == "distinct") expect_null(out$pooled) else {
          a <- both$per_site$A; b <- both$per_site$B
          if ("count" %in% names(a)) expect_equal(out$pooled$count, a$count + b$count, info = id)
          if (id == "mean") {
            values <- c(1:40, 5:64)
            expect_equal(out$pooled$mean, mean(values))
            expect_equal(out$pooled$sd, stats::sd(values))
          }
          if (id == "quantiles") expect_equal(out$pooled$value,
            (a$count * a$value + b$count * b$value) / (a$count + b$count))
          if (id == "range") {
            expect_equal(out$pooled$minimum, min(a$minimum, b$minimum))
            expect_equal(out$pooled$maximum, max(a$maximum, b$maximum))
          }
          if (id == "binary_rate") expect_equal(out$pooled$rate, .5)
        }
      }
    }
    if (id %in% c("count", "record_count")) {
      for (type in c("split", "combine", "both")) {
        empty_site <- run(type, c("A", "B", "Empty"))
        if (type != "combine") expect_equal(empty_site$per_site$Empty$count, 0)
        if (type != "split") expect_equal(empty_site$pooled$count, both$pooled$count)
      }
    }
    for (type in c("split", "combine", "both")) {
      if (type == "combine") expect_error(run(type, c("A", "B", "C")),
        "unavailable|site-local|suppressed") else {
        out <- run(type, c("A", "B", "C"))
        expect_equal(nrow(out$per_site$C), 0L, info = id)
        expect_null(out$pooled)
        if (type == "both") expect_true(any(grepl("C", out$meta$warnings, fixed = TRUE)))
      }
    }
  }
})
