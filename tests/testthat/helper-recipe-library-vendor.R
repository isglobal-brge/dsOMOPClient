# Helpers for opt-in integration tests against real PostgreSQL, MySQL and
# MariaDB services. A host environment variable is the explicit opt-in; normal
# package checks never attempt a network connection. The configured credential
# is used only for the isolated fixture and its temporary namespace.

.library_vendor_config <- function(dbms) {
  dbms <- match.arg(dbms, c("postgresql", "mysql", "mariadb"))
  prefix <- switch(dbms,
    postgresql = "DSOMOP_TEST_POSTGRES",
    mysql = "DSOMOP_TEST_MYSQL",
    mariadb = "DSOMOP_TEST_MARIADB"
  )
  env <- function(suffix, unset = "") {
    Sys.getenv(paste0(prefix, "_", suffix), unset = unset)
  }
  host <- env("HOST")
  if (!nzchar(host)) return(NULL)

  default_port <- if (identical(dbms, "postgresql")) "5432" else "3306"
  port <- suppressWarnings(as.integer(env("PORT", default_port)))
  if (length(port) != 1L || is.na(port) || port < 1L || port > 65535L) {
    stop(prefix, "_PORT must be an integer between 1 and 65535.",
         call. = FALSE)
  }
  database <- env("DATABASE", "dsomop")
  if (!grepl("^[A-Za-z_][A-Za-z0-9_]*$", database)) {
    stop(prefix, "_DATABASE must be a simple SQL identifier.", call. = FALSE)
  }
  default_admin <- if (identical(dbms, "postgresql")) "dsomop_admin" else "root"

  list(
    dbms = dbms,
    host = host,
    port = port,
    database = database,
    admin_user = env("ADMIN_USER", env("USER", default_admin)),
    admin_password = env("ADMIN_PASSWORD", env("PASSWORD", "dsomop"))
  )
}

.library_vendor_connection <- function(config) {
  if (identical(config$dbms, "postgresql")) {
    testthat::skip_if_not_installed("RPostgres")
    return(DBI::dbConnect(
      RPostgres::Postgres(), host = config$host, port = config$port,
      dbname = config$database, user = config$admin_user,
      password = config$admin_password
    ))
  }

  testthat::skip_if_not_installed("RMariaDB")
  DBI::dbConnect(
    RMariaDB::MariaDB(), host = config$host, port = config$port,
    dbname = config$database, user = config$admin_user,
    password = config$admin_password
  )
}

.library_vendor_namespace <- function() {
  random <- paste0(format(openssl::rand_bytes(4L)), collapse = "")
  token <- paste0("dsomop_it_", Sys.getpid(), "_", random)
  if (!grepl("^dsomop_it_[0-9]+_[0-9a-f]{8}$", token)) {
    stop("Could not generate a safe integration-test namespace.", call. = FALSE)
  }
  token
}

# Copy typed fixture columns into the isolated vendor namespace.
.library_copy_tables <- function(src, dest, schema = NULL) {
  tables <- sort(DBI::dbListTables(src))
  tables <- tables[!grepl("^sqlite_", tables)]
  for (tbl in tables) {
    df <- DBI::dbGetQuery(src, paste0("SELECT * FROM ", tbl))
    for (col in names(df)[grepl("_date$", names(df)) & vapply(df, is.character, logical(1))]) {
      df[[col]] <- as.Date(df[[col]])
    }
    for (col in names(df)[grepl("_datetime$", names(df)) & vapply(df, is.character, logical(1))]) {
      df[[col]] <- as.POSIXct(df[[col]], tz = "UTC")
    }
    for (col in names(df)[vapply(df, is.logical, logical(1)) & vapply(df, function(x) all(is.na(x)), logical(1))]) {
      # all-NULL columns arrive as logical: keep them numeric-compatible
      df[[col]] <- as.numeric(df[[col]])
    }
    id <- if (is.null(schema)) tbl else DBI::Id(schema = schema, table = tbl)
    text_cols <- names(df)[vapply(df, is.character, logical(1))]
    if (inherits(dest, "MariaDBConnection") && length(text_cols)) {
      # an empty character column would be created as VARCHAR(0)
      types <- stats::setNames(rep("VARCHAR(255)", length(text_cols)), text_cols)
      DBI::dbWriteTable(dest, id, df, overwrite = TRUE, field.types = types)
    } else {
      DBI::dbWriteTable(dest, id, df, overwrite = TRUE)
    }
  }
  invisible(tables)
}
