# Module: Recipe language 2.0 -- serialisation of the language objects
# (JSON / YAML export and import, recipe_to_code()).
#
# Every language-2 object is described by its constructor call ("ctor spec":
# the constructor name and its canonical arguments). The same spec drives the
# plain (JSON/YAML) form -- the arguments plus an `omop_ctor` tag --, the
# import (the constructor is called again, so imported objects are validated
# exactly like hand-written ones) and the generated R code.

.V2_TAGGED_CLASSES <- c("omop_timepoint", "omop_timepoints", "omop_visits", "omop_category_spec", "omop_category_order", "omop_category_recode", "omop_category_rollup", "omop_category_language", "omop_category_missing", "omop_category_binary", "omop_number_spec", "omop_number_unit", "omop_number_transform", "omop_number_round", "omop_number_expr", "omop_number_input", "omop_date_spec", "omop_date_source", "omop_variable_bundle", "omop_concept_set", "omop_event", "omop_predicate", "omop_unit",
                        "omop_criterion", "omop_window", "omop_bound", "omop_anchor",
                        "omop_index", "omop_any_of", "omop_end", "omop_coverage",
                        "omop_interval", "omop_censor", "omop_reducer", "omop_match",
                        "omop_match_item", "omop_param")

.V2_CTOR_TAG <- "omop_ctor"

.v2_is_tagged <- function(x) {
  inherits(x, .V2_TAGGED_CLASSES) || .v2_is_v2_variable(x) ||
    inherits(x,"omop_variable") && identical(x$format,"raw") && identical(x$table,"person")
}

# Constructor name and arguments that rebuild a language-2 object.
.v2_ctor_spec <- function(x) {
  if (!is.null(x$circe)) {
    options <- x$circe; x$circe <- NULL
    return(list(ctor = ".circeWrap", args = list(object = x, options = options)))
  }
  if(!is.null(attr(x,"omop_formula"))) {
    p<-.formulaProvenance(x);attr(x,"omop_formula")<-NULL
    return(list(ctor=".formulaRestore",args=list(variable=x,provenance=p)))
  }
  if(inherits(x,c("omop_timepoint","omop_timepoints","omop_visits"))) {a<-unclass(x);a$kind<-NULL;return(list(ctor=class(x)[1L],args=a))}
  if(inherits(x,"omop_variable") && !is.null(x$category_spec)) {
    s<-x$category_spec;x$category_spec<-NULL
    return(list(ctor="omop_category",args=list(variable=x,category_spec=s)))
  }
  if(inherits(x,c("omop_category_spec", "omop_category_order", "omop_category_recode", "omop_category_rollup", "omop_category_language", "omop_category_missing", "omop_category_binary"))) {
    a<-unclass(x);if(!inherits(x,"omop_category_rollup"))a$kind<-NULL
    return(list(ctor=class(x)[1L],args=a))
  }
  if(inherits(x,"omop_variable") && !is.null(x$number_spec) && !identical(x$kind,"reducer") && !(x$derived$kind %||% "") %in% .NUMBER_KINDS) {
    s<-x$number_spec;x$number_spec<-NULL
    return(list(ctor="omop_number",args=list(variable=x,number_spec=s)))
  }
  if(inherits(x,c("omop_number_spec","omop_number_unit","omop_number_transform","omop_number_round","omop_number_expr","omop_number_input"))) return(list(ctor=class(x)[1L],args=unclass(x)))
  if(inherits(x,"omop_date_spec")) return(list(ctor="omop_date_spec",args=unclass(x)))
  if(inherits(x,"omop_date_source")) {
    a<-unclass(x);a$kind<-NULL
    for(k in c("year","month","day")) if(!is.null(a[[k]])) a[[k]]<-if(a[[k]]$kind=="integer")a[[k]]$value else a[[k]]$name
    return(list(ctor="omop_date_components",args=a))
  }
  if(inherits(x,"omop_variable_bundle")) return(list(ctor="omop_date_parts",args=unclass(x)))
  if (.v2_is_v2_variable(x)) {
    if (identical(x$kind, "reducer")) {
      # Absent maps must not change existing recipe artifact fingerprints.
      return(list(ctor = "omop_variable",
                  args = c(list(name = x$name, event = x$event, reducer = x$reducer,
                              where = x$where, visit = x$visit,
                              broadcast = if (isTRUE(x$broadcast)) TRUE, date_spec=x$date_spec, number_spec=x$number_spec),
                           Filter(Negate(is.null), x[intersect(c("labels", "column_names"), names(x))]))))
    }
    if (identical(x$kind, "population_column")) {
      return(list(ctor = "omop_population_column", args = list(name = x$population_column),
                  name = x$name))
    }
    d <- x$derived
    if(identical(d$kind,"repeated"))return(list(ctor=".repeatedScalar",args=list(declaration=d,broadcast=x$broadcast),name=x$name))
    if(identical(d$kind,"category_reduce"))return(list(ctor="omop_category_reduce",args=list(variable=d$variable,reducer=d$reducer,broadcast=x$broadcast),name=x$name))
    if(identical(d$kind,"category_column"))return(list(ctor="omop_category_column",args=list(column=d$column,component=d$component),name=x$name))
    if(identical(d$kind,"category_rows"))return(list(ctor="omop_category_rows",args=list(event=d$source,value=d$value),name=x$name))
    if(identical(d$kind,"category_indicators"))return(list(ctor=".categoryIndicatorScalar",args=list(variable=d$variable,key=d$key,missing=d$missing),name=x$name))
    if((d$kind %||% "") %in% .NUMBER_KINDS) {
      ctor <- paste0("omop_",d$kind);d$kind<-NULL
      if(!is.null(d$source)){d$event<-d$source;d$source<-NULL}
      if(!is.null(d$count_kind)){d$kind<-d$count_kind;d$count_kind<-NULL}
      d$number_spec<-x$number_spec
      if(!ctor %in% c("omop_number_rows","omop_number_column","omop_number_daily")) d$broadcast<-x$broadcast
      return(list(ctor=ctor,args=d,name=x$name))
    }
    if((d$kind %||% "") %in% .DATE_KINDS) {
      kind<-d$kind;d$kind<-NULL
      if(kind=="date_part") {d$parts<-if(is.null(x$name)) d$part else setNames(d$part,x$name);d$part<-NULL}
      d$date_spec<-x$date_spec;d$broadcast<-x$broadcast
      return(list(ctor=switch(kind,calendar_date="omop_date",date_part="omop_date_parts",time_between="omop_time_between",age_at="omop_age_at"),args=d,name=x$name))
    }
    spec <- switch(d$kind,
      age = list(ctor = "omop_age", args = list(reference = d$reference,
                 reference_date = d$reference_date, bands = d$bands, age_breaks = d$age_breaks)),
      sex_mf = list(ctor = "omop_sex", args = list()),
      race = list(ctor = "omop_race", args = list()),
      ethnicity = list(ctor = "omop_ethnicity", args = list()),
      birth_year_band = list(ctor = "omop_birth_year_band", args = list(width = d$width)),
      died = list(ctor = "omop_died", args = list(before = d$before)),
      days_to_death = list(ctor = "omop_days_to_death", args = list()),
      n_observation_periods = list(ctor = "omop_n_observation_periods", args = list()),
      obs_duration = list(ctor = "omop_obs_duration", args = list(period_policy = d$period_policy)),
      prior_obs = list(ctor = "omop_prior_obs", args = list(reference_date = d$reference_date)),
      followup = list(ctor = "omop_followup", args = list(reference_date = d$reference_date)),
      observed_days = list(ctor = "omop_observed_days", args = list(window = d$window)),
      list(ctor = "omop_score", args = list(type = d$kind, reference_date = d$reference_date)))
    spec$name <- x$name
    return(spec)
  }
  if(inherits(x,"omop_variable") && identical(x$format,"raw") && identical(x$table,"person"))
    return(list(ctor="omop_variable",args=x[intersect(names(x),names(formals(omop_variable)))]))
  cls <- class(x)[[1L]]
  switch(cls,
    omop_param = list(ctor = "omop_param", args = list(
      name = x$name, type = x$type, default = x$default, description = x$description)),
    omop_param_op = list(ctor = ".v2_param_op", args = list(
      op = x$op, e1 = x$args[[1L]], e2 = if (length(x$args) > 1L) x$args[[2L]])),
    omop_concept_set = list(ctor = "omop_concept_set", args = c(list(
      concepts = x$concepts, descendants = x$descendants, mapped = x$mapped,
      exclude = x$exclude, name = x$name),
      if (!is.null(x$validity_policy)) list(validity_policy = x$validity_policy))),
    omop_event = switch(x$kind %||% "table",
      table = list(ctor = "omop_event", args = list(
        table = x$table, concepts = x$concepts, where = x$where, visit = x$visit,
        value = x$value, unit = x$unit, concept_col = x$concept_col, end = x$end,
        name = x$name, on_missing_table = x$on_missing_table)),
      episode_members = list(ctor = "omop_episode_members", args = list(
        episode = x$episode, tables = x$tables, where = x$where, name = x$name,
        on_missing_table = x$on_missing_table)),
      cost = list(ctor = "omop_cost", args = list(
        event = x$event, field = x$field, currency = x$currency, cost_type = x$cost_type,
        where = x$where, name = x$name, on_missing_table = x$on_missing_table))),
    omop_predicate = list(ctor = "omop_where_tree", args = list(tree = x$tree)),
    omop_unit = list(ctor = "omop_unit", args = list(
      target = x$target, convert = x$convert, unknown = x$unknown, censored = x$censored)),
    omop_criterion = switch(x$kind,
      has = list(ctor = "omop_has", args = list(event = x$event, n = x$n, op = x$op,
                                                window = x$window, distinct = x$distinct)),
      count_is = list(ctor = "omop_count_is", args = list(event = x$event, op = x$op, n = x$n,
                                                          window = x$window, distinct = x$distinct)),
      has_not = list(ctor = "omop_has_not", args = list(event = x$event, window = x$window,
                                                        nonmissing = x$nonmissing)),
      not = list(ctor = "omop_not", args = list(criterion = x$criterion)),
      all = list(ctor = "omop_all", args = unname(x$criteria)),
      any = list(ctor = "omop_any", args = unname(x$criteria)),
      person = list(ctor = "omop_person", args = list(where = x$where)),
      age_is = list(ctor = "omop_age_is", args = list(min = x$min, max = x$max,
                                                      reference = x$reference, year = x$year)),
      observed = list(ctor = "omop_observed", args = list(before = x$before, after = x$after,
                                                          gap = x$gap)),
      in_cohort = list(ctor = "omop_in_cohort",
                       args = list(cohort_definition_id = x$cohort_definition_id))),
    omop_window = list(ctor = "omop_window", args = list(start = x$start, end = x$end,
                                                         anchor = x$anchor)),
    omop_bound = list(ctor = "omop_bound", args = list(anchor = x$anchor, offset = x$offset)),
    omop_anchor = list(ctor = "omop_anchor", args = list(
      event = x$event, which = x$which, n = x$n, field = x$field, scope = x$scope,
      search = x$search)),
    omop_index = list(ctor = "omop_index", args = list(
      source = x$source, select = x$select, n = x$n, offset = x$offset, end = x$end,
      restrict_to_observation = x$restrict_to_observation)),
    omop_any_of = list(ctor = "omop_any_of", args = unname(x$arms)),
    omop_end = list(ctor = "omop_end", args = list(strategy = x$strategy, days = x$days,
                                                   pad = x$pad)),
    omop_coverage = list(ctor = "omop_coverage", args = list(
      policy = x$policy, on_ambiguous = x$on_ambiguous, on_missing = x$on_missing, gap = x$gap)),
    omop_interval = list(ctor = "omop_era", args = list(
      event = x$event, gap = x$gap, persistence = x$persistence, min_days = x$min_days,
      by = x$by, unmapped = x$unmapped, end = x$end, fallback = x$fallback,
      stockpile = x$stockpile, name = x$name)),
    omop_censor = list(ctor = "omop_censor", args = list(
      source = x$source, which = x$which, offset = x$offset, search = x$search,
      missing = x$missing, when_index_source = x$when_index_source)),
    omop_reducer = list(ctor = "omop_reduce", args = list(
      fn = x$fn, value = if(isFALSE(attr(x,"number_value_explicit"))) NULL else x$value, window = x$window, which = x$which, n = x$n,
      side = x$side, missing = x$missing, distinct = x$distinct, p = x$p, agg = x$agg,
      reference = x$reference, predicate = x$predicate, reference_date = x$reference_date,
      unit = x$unit, coverage = x$coverage, fills = x$fills,
      observed_only = x$observed_only)),
    omop_match = list(ctor = "omop_match", args = list(
      cases = x$cases, controls = x$controls, outcome = x$outcome, at = x$at,
      match = x$match, controls_per_case = x$controls_per_case,
      prior_outcome = x$prior_outcome, future_cases = x$future_cases,
      replacement = x$replacement, seed = x$seed, insufficient = x$insufficient,
      missing_strata = x$missing_strata, max_candidates = x$max_candidates)),
    omop_match_item = if (identical(x$kind, "age_band")) {
      list(ctor = "omop_age_band", args = list(width = x$width))
    } else {
      list(ctor = "omop_strata", args = list(event = x$event, window = x$window))
    },
    stop("No constructor spec for class ", cls, ".", call. = FALSE))
}

# Plain (JSON/YAML-ready) form of any value: language-2 objects become their
# tagged constructor arguments; everything else keeps its plain structure.
.v2_plain_value <- function(x) {
  if (.v2_is_tagged(x)) {
    spec <- .v2_ctor_spec(x)
    args <- lapply(spec$args, .v2_plain_value)
    out <- stats::setNames(list(spec$ctor), .V2_CTOR_TAG)
    if (length(args) && is.null(names(spec$args))) {
      # Positional (dots) constructors keep their items as one array.
      out$items <- unname(args)
    } else if (length(args)) {
      out <- c(out, args)
    }
    if (inherits(x, "omop_predicate")) {
      # JSON has one numeric kind. Preserve predicate literal storage without
      # changing its validated grammar or its emitted plan.
      storage <- .v2_predicate_numeric_storage(x$tree)
      if (length(storage)) out$omop_numeric_storage <- storage
    }
    if (!is.null(spec$name)) out$variable_name <- spec$name
    if (!is.null(x$simple)) out$omop_simple <- .v2_plain_value(x$simple)
    if (!is.null(attr(x, "omop_namespace", exact = TRUE))) {
      out$omop_namespace <- .v2_plain_value(attr(x, "omop_namespace", exact = TRUE))
    }
    return(out)
  }
  if (is.list(x) && !is.data.frame(x)) {
    nms <- names(x)
    out <- lapply(x, .v2_plain_value)
    attributes(out) <- NULL
    names(out) <- nms
    return(out)
  }
  # Named atomic vectors (e.g. c(factor = , offset = )) keep their names.
  if (is.atomic(x) && !is.null(names(x))) return(as.list(x))
  x
}

.v2_predicate_numeric_storage <- function(x, path = integer()) {
  if (is.numeric(x) && !is.object(x)) return(list(list(path = path, type = typeof(x))))
  storage <- list()
  if (is.list(x) && !.v2_is_tagged(x)) {
    for (i in seq_along(x)) {
      storage <- c(storage, .v2_predicate_numeric_storage(x[[i]], c(path, i)))
    }
  }
  storage
}

.v2_restore_predicate_storage <- function(tree, storage) {
  invalid <- function() stop("Invalid predicate numeric storage metadata.", call. = FALSE)
  restore <- function(node, path, type) {
    if (!length(path)) {
      if (!is.numeric(node) || is.object(node)) invalid()
      if (identical(type, "integer")) {
        if (anyNA(node) || any(!is.finite(node)) || any(node != trunc(node)) ||
            any(abs(node) > .Machine$integer.max)) invalid()
        return(as.integer(node))
      }
      if (!identical(type, "double")) invalid()
      return(as.numeric(node))
    }
    i <- path[[1L]]
    if (!is.list(node) || !is.numeric(i) || length(i) != 1L || is.na(i) ||
        i != trunc(i) || i < 1L || i > length(node)) invalid()
    node[[i]] <- restore(node[[i]], path[-1L], type)
    node
  }
  for (item in storage) {
    if (!is.list(item) || !identical(names(item), c("path", "type"))) invalid()
    tree <- restore(tree, unlist(item$path, use.names = FALSE), item$type)
  }
  tree
}

# Inverse of .v2_plain_value(): rebuild tagged objects through their
# constructors (re-validating them), recursively.
.v2_restore <- function(x) {
  if (!is.list(x) || is.data.frame(x)) return(x)
  ctor <- x[[.V2_CTOR_TAG]]
  if (is.null(ctor)) {
    nms <- names(x)
    out <- lapply(x, .v2_restore)
    names(out) <- nms
    return(out)
  }
  ctor <- as.character(ctor)[[1L]]
  allowed <- c(".circeWrap", ".formulaRestore","omop_number_daily","omop_category_column","omop_category_reduce","omop_timepoint", "omop_timepoints", "omop_visits", ".repeatedScalar", ".categoryIndicatorScalar", "omop_category_rows", "omop_category_indicators", "omop_category", "omop_category_spec", "omop_category_order", "omop_category_recode", "omop_category_rollup", "omop_category_language", "omop_category_missing", "omop_category_binary", "omop_number", "omop_number_spec", "omop_number_pipeline", "omop_number_unit", "omop_number_transform", "omop_number_round", "omop_number_expr", "omop_number_input", "omop_number_rows", "omop_number_column", "omop_number_count", "omop_number_change", "omop_number_derive", "omop_date_spec", "omop_date_components", "omop_date", "omop_date_parts", "omop_time_between", "omop_age_at", "omop_variable", "omop_population_column", "omop_age", "omop_sex", "omop_race",
               "omop_ethnicity", "omop_birth_year_band", "omop_died", "omop_days_to_death",
               "omop_n_observation_periods", "omop_obs_duration", "omop_prior_obs",
               "omop_followup", "omop_observed_days", "omop_score", "omop_concept_set",
               "omop_event", "omop_episode_members", "omop_cost", "omop_where_tree",
               "omop_unit", "omop_has", "omop_count_is", "omop_has_not", "omop_not", "omop_all",
               "omop_any", "omop_person", "omop_age_is", "omop_observed", "omop_in_cohort",
               "omop_window", "omop_bound", "omop_anchor", "omop_index", "omop_any_of",
               "omop_end", "omop_coverage", "omop_era", "omop_censor", "omop_reduce",
               "omop_match", "omop_age_band", "omop_strata", "omop_param", ".v2_param_op")
  if (!ctor %in% allowed) stop("Unknown language-2 object '", ctor, "' in the recipe.", call. = FALSE)
  numeric_storage <- x$omop_numeric_storage
  x$omop_numeric_storage <- NULL
  variable_name <- x$variable_name
  namespace <- x$omop_namespace
  simple <- x$omop_simple
  x$omop_simple <- NULL
  x$omop_namespace <- NULL
  x[[.V2_CTOR_TAG]] <- NULL
  x$variable_name <- NULL
  if (!is.null(x$items)) {
    args <- lapply(x$items, .v2_restore)
  } else {
    args <- lapply(x, .v2_restore)
    names(args) <- names(x)
    # JSON arrays of scalars come back as lists: restore atomic vectors (a
    # predicate tree, match items and nested objects stay lists).
    keep_list <- c("tree", "match", "criteria", "convert")
    if(startsWith(ctor,"omop_number"))keep_list<-c(keep_list,"breaks")
    for (nm in setdiff(names(args), keep_list)) {
      a <- args[[nm]]
      if (is.list(a) && length(a) > 0L && is.null(names(a)) &&
          all(vapply(a, function(e) is.atomic(e) && length(e) == 1L, logical(1)))) {
        args[[nm]] <- unlist(a, use.names = FALSE)
      }
    }
    if (identical(ctor, "omop_unit") && is.list(args$convert)) {
      args$convert <- lapply(args$convert, unlist)
    }
    if (identical(ctor, "omop_match") && is.list(args$match)) {
      args$match <- lapply(args$match, function(it) if (is.list(it)) it else as.character(it))
    }
  }
  # A NULL stored argument always equals its constructor default.
  if (!is.null(names(args))) args <- args[!vapply(args, is.null, logical(1))]
  if (ctor == "omop_variable") for (key in c("labels", "column_names")) {
    if (is.list(args[[key]])) args[[key]] <- .conceptMap(args[[key]],
      paste0("omop_variable(): ", key), key == "column_names", wire = TRUE)
  }
  if (ctor == "omop_date_parts" && is.list(args$parts)) args$parts <- unlist(args$parts, use.names = TRUE)
  obj <- do.call(ctor, args)
  if (!is.null(numeric_storage)) {
    if (!identical(ctor, "omop_where_tree") || !is.list(numeric_storage)) {
      stop("Invalid predicate numeric storage metadata.", call. = FALSE)
    }
    # Restore after constructor canonicalization, which may promote all IN
    # members together. Validate the resulting tree through the same grammar.
    tree <- .v2_restore_predicate_storage(obj$tree, numeric_storage)
    obj <- .v2_predicate(tree)
  }
  if (!is.null(variable_name) && inherits(obj, "omop_variable_bundle")) {
    obj <- .dateExpandBundles(setNames(list(obj), variable_name))[[1L]]
  }
  if (!is.null(variable_name)) obj$name <- variable_name
  if (!is.null(simple)) {
    obj$simple <- .v2_restore(simple)
    obj <- .simple_expand_tagged(obj)
  }
  if (!is.null(namespace)) {
    if (!inherits(obj, "omop_param") || !is.list(namespace) ||
        !all(vapply(namespace, function(step) {
          is.list(step) && (is.null(step$prefix) ||
            (is.character(step$prefix) && length(step$prefix) == 1L && !is.na(step$prefix))) &&
            is.list(step$maps)
        }, logical(1)))) {
      stop("Invalid parameter reference namespace in the recipe.", call. = FALSE)
    }
    attr(obj, "omop_namespace") <- namespace
  }
  obj
}

# R code that rebuilds a language-2 object.
.v2_codegen <- function(x) {
  if (inherits(x, "omop_param_op")) {
    # A parameter expression is written as R arithmetic on its placeholders.
    operand <- function(a) {
      if (inherits(a, "omop_param_op")) return(paste0("(", .v2_codegen(a), ")"))
      if (.v2_is_param(a)) return(.v2_codegen(a))
      .codegen_value(a)
    }
    if (length(x$args) == 1L) return(paste0("-", operand(x$args[[1L]])))
    return(paste(operand(x$args[[1L]]), x$op, operand(x$args[[2L]])))
  }
  spec <- .v2_ctor_spec(x)
  arg_code <- function(v) {
    if (.v2_is_tagged(v)) return(.codegen_raw(.v2_codegen(v)))
    if (.v2_has_tagged(v)) return(.codegen_raw(.v2_codegen_list(v)))
    v
  }
  args <- lapply(spec$args, arg_code)
  value_code <- function(a) if (inherits(a, "codegen_raw")) as.character(a) else .codegen_value(a)
  if (is.null(names(spec$args))) {
    parts <- vapply(args, value_code, "")
  } else {
    keep <- !vapply(args, is.null, logical(1))
    parts <- vapply(names(args)[keep], function(nm) {
      paste0(nm, " = ", value_code(args[[nm]]))
    }, "")
  }
  # Built by hand: do.call(.codegen_call, ...) would partially match an
  # argument called `fn` to its `fn_name` formal.
  code <- paste0(if(startsWith(spec$ctor,"."))paste0("dsOMOPClient:::",spec$ctor) else spec$ctor, "(", paste(parts, collapse = ", "), ")")
  if (inherits(x, "omop_predicate") &&
      !identical(.v2_tree_canonical(x$tree), x$tree)) {
    # Validate the original tree before embedding it: restoring literal
    # storage must never reinstate a malformed field canonicalization dropped.
    .v2_check_predicate_tree(x$tree)
    # Its IN canonicalizer promotes mixed numeric members. The generated
    # closure retains the already-validated original literal storage.
    code <- paste0("(function(x) { x$tree <- ", value_code(arg_code(x$tree)),
                   "; x })(", code, ")")
  }
  if (!is.null(x$simple)) {
    code <- paste0("(function(x) { x$simple <- ", .v2_codegen_list(x$simple),
                   "; x })(", code, ")")
  }
  namespace <- attr(x, "omop_namespace", exact = TRUE)
  if (!is.null(namespace)) {
    code <- paste0("structure(", code, ", omop_namespace = ", .codegen_value(namespace), ")")
  }
  code
}

# A serialised visit restriction: "index" or list(type = <ids>).
.v2_restore_visit <- function(x) {
  if (is.null(x) || is.character(x)) return(x)
  if (is.list(x) && !is.null(x$type)) return(list(type = as.integer(unlist(x$type))))
  x
}

# Does x hold a language-2 object at any depth?
.v2_has_tagged <- function(x) {
  if (.v2_is_tagged(x)) return(TRUE)
  is.list(x) && !is.data.frame(x) && any(vapply(x, .v2_has_tagged, logical(1)))
}

# R code of a (possibly named) list mixing language-2 objects and plain values.
.v2_codegen_list <- function(x) {
  nms <- names(x)
  parts <- vapply(seq_along(x), function(i) {
    el <- x[[i]]
    code <- if (.v2_is_tagged(el)) .v2_codegen(el) else
      if (.v2_has_tagged(el)) .v2_codegen_list(el) else .codegen_value(el)
    if (!is.null(nms) && nzchar(nms[[i]])) paste0(.codegen_name(nms[[i]]), " = ", code) else code
  }, "")
  paste0("list(", paste(parts, collapse = ", "), ")")
}
