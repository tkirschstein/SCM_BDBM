# =============================================================================
# webR-Unterstützung für den HTML-Reader
# -----------------------------------------------------------------------------
# Jedes Kapitel lädt diese Datei in einem versteckten Chunk am Anfang
#   source("../R/webr_setup.R")
# und ruft am Ende in einem versteckten Chunk
#   webr_abschluss()
# auf. In der HTML-Fassung wird dann jeder sichtbare R-Chunk als Zelle ausgegeben,
# die im Browser ausführbar ist (Erweiterung quarto-webr). Die beim Rendern
# erzeugte Ausgabe bleibt darunter stehen. In der PDF-Fassung ändert sich nichts.
#
# Damit jede Zelle für sich lauffähig ist, legt webr_abschluss() alle Objekte,
# die das Kapitel beim Rendern erzeugt hat (Daten, Ergebnisse, Funktionen), als
# Schnappschuss in einer versteckten Setup-Zelle ab. Der Browser muss den Code des
# Kapitels also nicht erneut ausführen.
#
# Chunk-Optionen:
#   webr: false   -> normaler R-Chunk ohne webR-Zelle
#   webr: true    -> Zelle erzwingen (auch wenn der Code nach plotly o. Ä. aussieht)
#
# Ohne Zelle bleiben automatisch Chunks mit eval: false sowie Chunks, die
# plotly, leaflet, osrm oder sf verwenden (im Browser nicht sinnvoll lauffähig).
# =============================================================================

webr_html <- knitr::is_html_output()

# Code, der im Browser nicht laufen soll (interaktive HTML-Widgets, Web-APIs, Geodaten)
webr_muster_ohne_zelle <- paste0(
  "plot_ly|plotly|ggplotly|leaflet|osrm|\\bst_[a-z_]+\\(|library\\(sf\\)|",
  "htmlwidgets|DT::datatable"
)

# Hilfsfunktionen aus R/scm_helpers.R, die plotly-Grafiken erzeugen
webr_plotly_funktionen <- function(env = knitr::knit_global()) {
  n <- ls(env)
  n[vapply(n, function(x) {
    f <- get(x, envir = env)
    is.function(f) && any(grepl("plot_ly|plotly|add_trace|layout\\(", deparse(body(f))))
  }, logical(1))]
}

# Anpassungen des angezeigten Codes für den Browser
webr_code_browser <- function(code) {
  code <- sub("^(\\s*)library\\(tidyverse\\).*$",
              "\\1# library(tidyverse)  # im Browser: dplyr, tidyr, purrr, tibble, ggplot2 und stringr sind geladen",
              code)
  code <- sub("^(\\s*)library\\(kableExtra\\).*$",
              "\\1# library(kableExtra)  # im Browser: Tabellen erscheinen als Text",
              code)
  code <- sub("^(\\s*)library\\(ROI\\.plugin\\.glpk\\).*$",
              "\\1library(ROI.plugin.lpsolve)  # im Browser: lpSolve statt GLPK",
              code)
  code <- gsub("solver = \"glpk\"", "solver = \"lpsolve\"", code, fixed = TRUE)
  code
}

# Pakete, die Zellen nur über paket::funktion() nutzen (werden im Browser installiert,
# aber nicht geladen, z. B. MASS::mvrnorm() ohne dplyr::select() zu überdecken)
webr_ns_pakete <- character(0)
webr_ns_merken <- function(code) {
  p <- unlist(regmatches(code, gregexpr("\\b[A-Za-z][A-Za-z0-9.]*(?=:::?)", code, perl = TRUE)))
  webr_ns_pakete <<- union(webr_ns_pakete, p)
}

webr_opt <- function(options, name) {
  v <- options[[name]]
  if (is.null(v)) v <- options[[gsub("-", ".", name)]]
  v
}

if (webr_html) {
  knitr::opts_hooks$set(echo = function(options) {
    erzwingen <- isTRUE(options$webr)
    if (!isTRUE(options$echo) || isFALSE(options$webr) || isFALSE(options$eval) ||
        isFALSE(options$include)) return(options)
    code <- paste(options$code, collapse = "\n")
    pf <- webr_plotly_funktionen()
    muster <- webr_muster_ohne_zelle
    if (length(pf)) muster <- paste0(muster, "|\\b(", paste(pf, collapse = "|"), ")\\(")
    if (!erzwingen && grepl(muster, code)) return(options)
    options$echo <- FALSE
    options$webr_cell <- TRUE
    options
  })
  knitr::knit_hooks$set(webr_cell = function(before, options, envir) {
    if (!before) return(invisible(NULL))
    code <- paste(webr_code_browser(options$code), collapse = "\n")
    webr_ns_merken(code)
    paste0("\n```{webr-r}\n", code, "\n```\n")
  })
}

# --- Schnappschuss ------------------------------------------------------------

# Objekt -> gzip-komprimierte Serialisierung als Hex-Zeichenkette
webr_hex <- function(x) {
  r <- memCompress(serialize(x, NULL, xdr = TRUE), type = "gzip")
  paste(as.character(r), collapse = "")
}

webr_abschluss <- function(env = knitr::knit_global(), max_bytes = 2e6,
                           dateien = c("../R/scm_functions.R", "../R/scm_helpers.R")) {
  if (!webr_html) return(invisible(NULL))
  namen <- ls(env, all.names = TRUE)
  namen <- namen[!grepl("^(webr_|\\.webr|\\.Random\\.seed$)", namen)]
  ohne  <- c("htmlwidget", "plotly", "leaflet", "sf", "sfc", "knit_asis")
  teile <- character(0)
  for (n in namen) {
    obj <- get(n, envir = env)
    if (inherits(obj, ohne)) next
    if (is.function(obj)) obj <- utils::removeSource(obj)
    h <- tryCatch(webr_hex(obj), error = function(e) NULL)
    if (is.null(h) || nchar(h) / 2 > max_bytes) next
    teile <- c(teile, sprintf("  %s = \"%s\"", deparse(n), h))
  }
  rdat <- dateien[file.exists(dateien)]
  rteile <- vapply(rdat, function(d) {
    sprintf("  %s = \"%s\"", deparse(basename(d)), webr_hex(readLines(d, encoding = "UTF-8")))
  }, character(1))
  basis <- c("base", "stats", "utils", "graphics", "grDevices", "methods", "tools",
             "kableExtra", "plotly", "leaflet", "sf", "osrm", "webr")
  ns <- setdiff(webr_ns_pakete, basis)
  ns <- ns[vapply(ns, function(p) requireNamespace(p, quietly = TRUE), logical(1))]
  setup <- c(
    "#| context: setup",
    ".webr_lade <- function(h) unserialize(memDecompress(as.raw(strtoi(",
    "  substring(h, seq(1, nchar(h), 2), seq(2, nchar(h), 2)), 16L)), type = \"gzip\"))",
    "# R-Hilfsdateien des Readers, damit source(\"../R/...\") funktioniert",
    "dir.create(\"../R\", showWarnings = FALSE)",
    "local({ d <- list(", paste(rteile, collapse = ",\n"), ")",
    "  for (n in names(d)) writeLines(.webr_lade(d[[n]]), file.path(\"../R\", n), useBytes = TRUE) })",
    "# kableExtra wird im Browser nicht geladen: Tabellen erscheinen als Text",
    "if (!\"kableExtra\" %in% loadedNamespaces()) {",
    "  kbl <- function(x, format = NULL, booktabs = NULL, escape = NULL, linesep = NULL,",
    "                  longtable = NULL, table.attr = NULL, ...) knitr::kable(x, format = \"simple\", ...)",
    "  kable_styling <- column_spec <- row_spec <- pack_rows <- add_header_above <-",
    "    footnote <- collapse_rows <- scroll_box <- function(kable_input, ...) kable_input",
    "}",
    "options(knitr.kable.format = \"simple\")",
    sprintf("for (p in c(%s)) if (!requireNamespace(p, quietly = TRUE)) webr::install(p, quiet = TRUE)",
            paste(deparse(ns), collapse = "")),
    "# Objekte des Kapitels (Stand beim Erstellen des Readers)",
    "local({ o <- list(", paste(teile, collapse = ",\n"), ")",
    "  for (n in names(o)) tryCatch(assign(n, .webr_lade(o[[n]]), envir = globalenv()),",
    "    error = function(e) NULL) })",
    "rm(.webr_lade)"
  )
  knitr::asis_output(paste0("\n```{webr-r}\n", paste(setup, collapse = "\n"), "\n```\n"))
}
