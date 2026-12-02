# A diagram of explicit references in the public language-2 plan. Full plan
# details sit alongside it; implicit defaults are explained by recipe_explain().
.studio_plan_graph <- function(plan) {
  slots <- c("concept_sets", "events", "intervals", "populations", "variables", "outputs")
  nodes <- do.call(rbind, lapply(seq_along(slots), function(i) {
    names <- names(plan[[slots[[i]]]])
    if (!length(names)) return(NULL)
    data.frame(id = paste(slots[[i]], names, sep = ":"), name = names,
      slot = slots[[i]], x = (i - 1) * 210 + 10, y = seq_along(names) * 65,
      stringsAsFactors = FALSE)
  }))
  if (is.null(nodes)) return(list(nodes = data.frame(), edges = list()))
  edges <- list()
  references <- list(concept_set = "concept_sets", event = "events", interval = "intervals",
    population = "populations", parent = "populations", parent_id = "populations",
    cases = "populations", controls = "populations", variable = "variables", variables = "variables",
    output = "outputs", rows = c("populations", "events", "intervals", "outputs"))
  scan <- function(value, target, key = "", slot = "") {
    sources <- references[[key]]
    if (key == "members" && slot == "populations") sources <- "populations"
    if (!is.null(sources) && is.character(value)) {
      for (name in value) {
        hits <- nodes$id[nodes$slot %in% sources & nodes$name == name]
        # Ambiguous shorthand stays in the full plan instead of inventing an edge.
        if (length(hits) == 1L) edges[[length(edges) + 1L]] <<- c(from = hits, to = target)
      }
    }
    if (is.list(value)) for (i in seq_along(value)) {
      child <- if (is.null(names(value))) key else names(value)[[i]]
      scan(value[[i]], target, child, slot)
    }
  }
  for (i in seq_len(nrow(nodes))) scan(plan[[nodes$slot[[i]]]][[nodes$name[[i]]]],
                                      nodes$id[[i]], slot = nodes$slot[[i]])
  list(nodes = nodes, edges = unique(edges))
}

.studio_plan_graph_ui <- function(plan) {
  graph <- .studio_plan_graph(plan)
  nodes <- graph$nodes
  if (!nrow(nodes)) return(.studio_blank("The plan has no definitions yet."))
  height <- max(nodes$y) + 65
  published <- unlist(plan$publish, use.names = FALSE)
  shiny::tags$details(open = TRUE, shiny::tags$summary("Explicit plan references"),
    .studio_blank("Arrows follow named references. The full plan below preserves every field; the explanation describes implicit defaults."),
    shiny::div(class = "studio-scroll", shiny::tags$svg(
      xmlns = "http://www.w3.org/2000/svg", width = "100%", height = height,
      viewBox = paste("0 0 1260", height), style = "height:auto;max-width:1260px",
      role = "img", `aria-label` = "Recipe plan definitions and their explicit references",
      shiny::tags$defs(shiny::tags$marker(id = "studio-arrow", viewBox = "0 0 10 10",
        refX = 9, refY = 5, markerWidth = 6, markerHeight = 6, orient = "auto-start-reverse",
        shiny::tags$path(d = "M 0 0 L 10 5 L 0 10 z", fill = "#94a3b8"))),
      lapply(graph$edges, function(edge) {
        a <- nodes[nodes$id == edge[["from"]], ]; b <- nodes[nodes$id == edge[["to"]], ]
        shiny::tags$line(x1 = a$x + 185, y1 = a$y + 22, x2 = b$x, y2 = b$y + 22,
          stroke = "#94a3b8", `marker-end` = "url(#studio-arrow)")
      }),
      lapply(seq_len(nrow(nodes)), function(i) shiny::tags$g(
        shiny::tags$title(paste(nodes$slot[[i]], nodes$name[[i]], sep = ": ")),
        shiny::tags$rect(x = nodes$x[[i]], y = nodes$y[[i]], width = 185, height = 45,
          rx = 6, fill = if (nodes$slot[[i]] == "outputs" && nodes$name[[i]] %in% published) "#dbeafe" else "#f1f5f9",
          stroke = "#94a3b8"),
        shiny::tags$text(x = nodes$x[[i]] + 8, y = nodes$y[[i]] + 16, `font-size` = 10,
          fill = "#64748b", nodes$slot[[i]]),
        shiny::tags$text(x = nodes$x[[i]] + 8, y = nodes$y[[i]] + 33, `font-size` = 12,
          fill = "#1e293b", nodes$name[[i]])))))
  )
}
