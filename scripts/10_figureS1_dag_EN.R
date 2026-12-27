# The English supplementary DAGs are independent of the fitted models.
library(dagitty)
library(grid)
Sys.setenv(TZ = "America/Guayaquil")

adjusted <- c(MaternalAge = "Maternal age", EducationalLevel = "Educational level",
              MaritalStatus = "Marital status", HealthInsurance = "Health insurance",
              EthnicGroup = "Ethnic group", Year = "Year of delivery")
unmeasured <- c("Parity", "Motivation", "Comorbidity")
node_names <- c(adjusted, X = "Psychoprophylaxis", PriorCesarean = "Recorded history of cesarean delivery",
                Parity = "Parity", Motivation = "Maternal motivation", Comorbidity = "Comorbidity",
                Visits = "Number of prenatal visits", Risk = "Obstetric risk at admission",
                Timing = "Timing of delivery", GA = "Gestational age at delivery",
                Care = "Intrapartum care (companion, position, anesthesia)", Mode = "Mode of delivery")
common <- c(paste(names(adjusted), "-> X"), paste(names(adjusted), "-> Y"),
            paste(unmeasured, "-> X"), paste(unmeasured, "-> Y"),
            "MaternalAge -> Parity", "EthnicGroup -> EducationalLevel", "EducationalLevel -> HealthInsurance",
            "Motivation -> Visits", "Comorbidity -> Visits", "Visits -> X",
            "Comorbidity -> Risk", "X -> Risk", "X -> Care", "Care -> Y",
            "X -> Timing", "Parity -> Timing", "Comorbidity -> Timing", "MaternalAge -> Timing",
            "Timing -> GA", "Parity -> PriorCesarean", "PriorCesarean -> X", "PriorCesarean -> Y",
            "X -> Mode", "Parity -> Mode")
panels <- list(
  A = list(outcome = "Cesarean delivery", selection = c("GA", "PriorCesarean"),
           model = names(adjusted), edges = c(common, "Y -> Timing", "Y -> Mode")),
  B = list(outcome = "Episiotomy", selection = c("GA", "Mode"),
           model = c(names(adjusted), "PriorCesarean"),
           edges = c(common, "PriorCesarean -> Mode", "PriorCesarean -> Timing",
                     "MaternalAge -> Mode", "Mode -> Timing", "Mode -> Y", "Timing -> Y"))
)
make_dag <- function(panel) {
  markers <- c(X = "exposure", Y = "outcome", setNames(rep("latent", 3), unmeasured),
               setNames(rep("adjusted", length(panel$selection)), panel$selection))
  dagitty(paste0("dag {\n",
                 paste0("  ", names(markers), " [", markers, "]", collapse = "\n"), "\n",
                 paste0("  ", panel$edges, collapse = "\n"), "\n}"))
}
dags <- lapply(panels, make_dag)
stopifnot(all(vapply(dags, isAcyclic, logical(1))))

# [adjusted] encodes design selection in the exported DAGs. Model covariates
# are passed separately so that they are not forced into minimal-set searches.
path_report <- function(g, condition, label) {
  pp <- paths(g, Z = condition, directed = FALSE, limit = 200000)
  stopifnot("Path enumeration did not reach its limit" = length(pp$paths) < 200000L)
  open <- unique(pp$paths[pp$open & grepl(" <- ", pp$paths, fixed = TRUE)])
  open <- open[order(nchar(open), open)]
  c(sprintf("%s (%d open biasing paths)", label, length(open)),
    if (length(open)) paste0("  ", open) else "  None")
}
diagnose <- function(id) {
  panel <- panels[[id]]
  g <- dags[[id]]
  observed <- g
  latents(observed) <- character()
  names_report <- c(node_names, Y = panel$outcome)
  c(paste0("Panel ", id, " — ", panel$outcome),
    paste("Selection by design:", paste(panel$selection, collapse = ", ")),
    paste("Covariates used in the fitted model:", paste(panel$model, collapse = ", ")),
    "Node key", paste0("  ", names(names_report), " = ", names_report),
    unlist(lapply(c("Latent", "Observed"), function(status) {
      dag <- if (status == "Latent") g else observed
      before <- dag
      adjustedNodes(before) <- character()
      sets_before <- adjustmentSets(before, type = "minimal")
      sets <- adjustmentSets(dag, type = "minimal")
      format_sets <- function(sets) if (length(sets)) {
        vapply(sets, function(s) paste0("  {", paste(s, collapse = ", "), "}"), character(1))
      } else "  None"
      fitted_ok <- isAdjustmentSet(dag, panel$model)
      c("", paste("Parity, maternal motivation, and comorbidity:", tolower(status)),
        paste("Sufficient adjustment set before design selection:", if (length(sets_before)) "YES" else "NO"),
        format_sets(sets_before),
        paste("Sufficient adjustment set with design selection:", if (length(sets)) "YES" else "NO"),
        format_sets(sets),
        paste("Fitted covariates sufficient with design selection:", if (fitted_ok) "YES" else "NO"),
        path_report(dag, union(panel$selection, panel$model), "With selection and fitted covariates"),
        if (status == "Observed") {
          path_report(dag, union(c(panel$selection, panel$model), unmeasured),
                      "With selection, fitted covariates, and all three additionally observed variables")
        })
    })), "")
}

# Graphviz routes edges around fixed node locations. Grid renders the styles
# and Arial labels at a fixed physical size. The six adjusted covariates share
# a visual container and two arrows representing six edges each.
nodes <- data.frame(
  id = c("Adjusted", "Parity", "Motivation", "Comorbidity", "Visits", "Risk",
         "X", "Care", "Y", "PriorCesarean", "Mode", "Timing", "GA"),
  x = c(8.5, 2.25, 8.5, 14.65, 2.25, 14.65, 2.25, 8.5, 14.65, 2.25, 6.5, 10.55, 14.65),
  y = c(8.10, 6.45, 6.45, 6.45, 4.95, 4.95, 3.30, 3.30, 3.30, 0.95, 0.95, 0.95, 0.95),
  w = c(11.7, 2.25, 3.6, 2.8, 3.3, 3.3, 3.6, 4.5, 3.65, 3.9, 3.0, 3.2, 3.65),
  h = c(1.05, 0.72, 0.72, 0.72, 0.94, 0.94, 1.05, 1.20, 1.08, 1.27, 1.03, 0.78, 1.13),
  label = c("Maternal age    •    Educational level    •    Marital status\nHealth insurance    •    Ethnic group    •    Year of delivery",
            "Parity", "Maternal motivation", "Comorbidity", "Number of\nprenatal visits",
            "Obstetric risk\nat admission", "Exposure\nPsychoprophylaxis",
            "Intrapartum care\n(companion, position,\nanesthesia)", "",
            "Recorded history of\ncesarean delivery", "Mode of delivery",
            "Timing of delivery", "Gestational age\nat delivery\n≥ 37 weeks"),
  role = c("adjusted", "latent", "latent", "latent", "uncertain", "mediator",
           "exposure", "mediator", "outcome", "", "", "other", "selection")
)
style <- data.frame(
  row.names = c("adjusted", "latent", "uncertain", "mediator", "exposure", "outcome", "selection", "other"),
  fill = c("#E0F0E5", "#F0F0F0", "#EFE4F7", "#FFF1BF", "#DCEBF8", "#FFFFFF", "#FAE3E2", "#FFFFFF"),
  stroke = c("#2C6946", "#626262", "#734A91", "#825F12", "#234360", "#1F2933", "#A63638", "#555555")
)
font <- "Arial"
cm <- function(value) unit(value, "cm")
draw_node <- function(x, y, w, h, role, label, text_size = 8.15) {
  s <- style[role, ]
  gp <- gpar(fill = s$fill, col = s$stroke, lwd = if (role %in% c("exposure", "outcome")) 1.75 else 0.85,
             lty = if (role == "latent") "dashed" else "solid")
  box <- function(gp, w, h) grid.rect(cm(x), cm(y), cm(w), cm(h), gp = gp)
  if (role == "exposure") {
    grid.roundrect(cm(x), cm(y), cm(w), cm(h), r = cm(h / 2), gp = gp)
  } else if (role %in% c("outcome", "mediator", "uncertain")) {
    cut <- min(w * 0.17, h * 0.22)
    xs <- switch(role, outcome = c(-w/2 + cut, w/2 - cut, w/2, w/2 - cut, -w/2 + cut, -w/2),
                 mediator = c(-w/2 + cut, w/2 - cut, w/2, w/2, w/2 - cut, -w/2 + cut, -w/2, -w/2),
                 uncertain = c(-w/2 + cut, w/2, w/2 - cut, -w/2))
    ys <- switch(role, outcome = c(h/2, h/2, 0, -h/2, -h/2, 0),
                 mediator = c(h/2, h/2, h/2-cut, -h/2+cut, -h/2, -h/2, -h/2+cut, h/2-cut),
                 uncertain = c(h/2, h/2, -h/2, -h/2))
    grid.polygon(cm(x + xs), cm(y + ys), gp = gp)
  } else if (role == "adjusted") {
    grid.roundrect(cm(x), cm(y), cm(w), cm(h), r = cm(0.11), gp = gp)
  } else {
    box(gp, w, h)
    if (role == "selection") box(gpar(col = s$stroke, fill = NA, lwd = 0.7), w - 0.13, h - 0.13)
  }
  if (nzchar(label)) {
    grid.text(label, cm(x), cm(y), gp = gpar(fontfamily = font, fontsize = text_size, lineheight = 1.03,
                                            fontface = if (role %in% c("exposure", "outcome")) "bold" else "plain"))
  }
}

route <- function(id, n) {
  ed <- edges(dags[[id]])
  # Within-group arrows and age's distinct edges are documented in the code.
  ed <- ed[!ed$v %in% names(adjusted) | ed$w %in% c("X", "Y"), c("v", "w")]
  ed$v[ed$v %in% names(adjusted)] <- "Adjusted"
  ed <- unique(ed)
  stopifnot(all(c(ed$v, ed$w) %in% n$id))
  dot_file <- tempfile(fileext = ".dot")
  dot <- c("digraph {",
           "graph [splines=true, overlap=true]; node [label=\"\", fixedsize=true]; edge [arrowhead=none];",
           sprintf('%s [pos="%.5f,%.5f!", width=%.5f, height=%.5f, shape=%s];',
                   n$id, n$x / 2.54 * 72, n$y / 2.54 * 72, n$w / 2.54, n$h / 2.54,
                   ifelse(n$role %in% c("exposure", "outcome"), "ellipse", "box")),
           paste0(ed$v, " -> ", ed$w, ";"), "}")
  writeLines(dot, dot_file)
  plain <- system2("neato", c("-n2", "-Tplain", shQuote(dot_file)), stdout = TRUE)
  stopifnot(is.null(attr(plain, "status")))
  parts <- strsplit(plain, " +")
  ref <- Filter(function(x) x[1] == "node" && x[2] == "X", parts)[[1]]
  offset <- unlist(n[n$id == "X", c("x", "y")], use.names = FALSE) - as.numeric(ref[3:4]) * 2.54
  lines <- Filter(function(x) x[1] == "edge", parts)
  stopifnot(length(lines) == nrow(ed))
  lapply(lines, function(row) {
    k <- as.integer(row[4])
    xy <- matrix(as.numeric(row[seq_len(2 * k) + 4L]), ncol = 2, byrow = TRUE)
    list(from = row[2], to = row[3], xy = sweep(xy * 2.54, 2, offset, "+"))
  })
}
panel_nodes <- lapply(names(panels), function(id) {
  n <- nodes
  n$label[n$id == "Y"] <- paste("Outcome", panels[[id]]$outcome, sep = "\n")
  n$role[n$id == "PriorCesarean"] <- if (id == "A") "selection" else "adjusted"
  n$role[n$id == "Mode"] <- if (id == "A") "mediator" else "selection"
  if (id == "A") n$label[n$id == "PriorCesarean"] <- "Recorded history of\ncesarean delivery\nNo prior cesarean"
  if (id == "B") n$label[n$id == "Mode"] <- "Mode of delivery\nVaginal delivery"
  n
})
routes <- Map(route, names(panels), panel_nodes)

draw_panel <- function(id, n, paths, bottom) {
  pushViewport(viewport(x = 0, y = cm(bottom), just = c("left", "bottom"),
                        width = cm(17), height = cm(9.1)))
  grid.text(id, cm(0.40), cm(8.80), just = "left", gp = gpar(fontfamily = font, fontsize = 11, fontface = "bold"))
  for (path in paths) {
    xy <- path$xy
    k <- nrow(xy)
    stopifnot(k >= 4L && (k - 1L) %% 3L == 0L)
    for (i in seq(1, k - 3L, by = 3L)) {
      ix <- i + 0:3
      grid.bezier(cm(xy[ix, 1]), cm(xy[ix, 2]),
                  arrow = if (i + 3L == k) arrow(type = "closed", length = cm(0.12)),
                  gp = gpar(col = "#565E64", fill = "#565E64", lwd = 0.63))
    }
  }
  for (i in seq_len(nrow(n))) {
    row <- n[i, ]
    draw_node(row$x, row$y, row$w, row$h, row$role, row$label)
  }
  popViewport()
}

draw_figure <- function() {
  grid.newpage()
  grid.rect(gp = gpar(fill = "white", col = NA))
  draw_panel("A", panel_nodes[[1]], routes[[1]], 11.35)
  draw_panel("B", panel_nodes[[2]], routes[[2]], 2.20)
  legend <- c(exposure = "Exposure", outcome = "Outcome", adjusted = "Adjusted covariates",
              latent = "Unmeasured", uncertain = "Uncertain timing\n(sensitivity only)",
              mediator = "Mediator or\npost-exposure", selection = "Selection by design", other = "Other node")
  for (i in seq_along(legend)) {
    x <- 0.50 + ((i - 1L) %% 4L) * 4.13
    y <- 1.65 - ((i - 1L) %/% 4L) * 0.48
    draw_node(x + 0.28, y, 0.52, 0.32, names(legend)[i], "")
    grid.text(legend[i], cm(x + 0.65), cm(y), just = "left",
              gp = gpar(fontfamily = font, fontsize = 8))
  }
  grid.text("Arrows from the green group apply to each covariate.", cm(0.51), cm(0.57), just = "left",
            gp = gpar(fontfamily = font, fontsize = 8))
}

fig_dir <- "productos/figuras"
csv_dir <- "productos/csv"
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(csv_dir, recursive = TRUE, showWarnings = FALSE)
for (id in names(dags)) {
  writeLines(unclass(dags[[id]]), file.path(csv_dir, paste0("10_dag_panel_", id, ".txt")))
}
writeLines(c("Figure S1. Adjustment diagnostics for the hypothesized DAGs",
             "Panel A illustrates P2. The P1T and PN analyses use different outcomes and do not share the P2 prior-cesarean restriction.",
             "Panel A's outcome-to-timing arrow represents planned cesarean delivery. Mode summarizes delivery classification in this illustration.",
             "The plot groups adjusted covariates and omits their separate arrows to other nodes for legibility. The dagitty files retain those arrows.",
             "Panel A retains the open path X -> Timing <- Y after conditioning on gestational age, even if the three latent variables are observed.",
             "Panel B conditions on Mode, which lies on X -> Mode -> Y. Blocking the enumerated noncausal paths with additionally observed variables does not restore identification of the total effect by standard covariate adjustment.",
             "Paths use the node identifiers in the node key. The selected nodes are conditioned on as required by the design.",
             "", unlist(lapply(names(dags), diagnose))),
           file.path(csv_dir, "10_dag_adjustment.txt"))

height <- 20.65
stem <- file.path(fig_dir, "FigureS1_DAG_EN")
render <- function(format, open_device, ...) {
  open_device(paste0(stem, ".", format), ...)
  on.exit(dev.off())
  draw_figure()
}
render("svg", svg, width = 17 / 2.54, height = height / 2.54, bg = "white")
svg_path <- paste0(stem, ".svg")
svg_text <- readLines(svg_path)
root <- which(startsWith(svg_text, "<svg "))
stopifnot(length(root) == 1L)
svg_text[root] <- sub('width="[0-9.]+" height="[0-9.]+"',
                      sprintf('width="17cm" height="%gcm"', height), svg_text[root])
writeLines(svg_text, svg_path)
render("tiff", tiff, width = 17, height = height, units = "cm", res = 600,
       compression = "lzw", type = "cairo", bg = "white")
render("png", png, width = 17, height = height, units = "cm", res = 600, type = "cairo", bg = "white")
