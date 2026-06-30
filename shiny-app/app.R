# ============================================================================
# app.R - Apex / VAST Challenge 2026 MC1 Shiny app
# Single-file launcher: attaches packages, sources data + modules, builds UI.
# Run with:  shiny::runApp()   (from the shiny-app/ directory)
# ============================================================================

# ---- Packages ---------------------------------------------------------------
if (!requireNamespace("pacman", quietly = TRUE)) install.packages("pacman")
pacman::p_load(
  shiny, bslib, shinycssloaders,
  tidyverse, jsonlite,
  ggiraph, DT, scales
)

# ---- Data + shared objects (fails fast with a clear message if JSON missing)
# data_prep.R also defines the shared apex_dt_options() helper.
source("R/data_prep.R", local = TRUE)

# ---- Modules ----------------------------------------------------------------
source("R/mod_overview.R",    local = TRUE)
source("R/mod_timeline.R",   local = TRUE)
source("R/mod_intent.R",      local = TRUE)
source("R/mod_heatmap.R",     local = TRUE)
source("R/mod_network.R",     local = TRUE)
source("R/mod_indicators.R",  local = TRUE)
source("R/mod_evidence.R",    local = TRUE)

# ---- Theme ------------------------------------------------------------------
# Signal-monochrome "case file" identity: ink on paper, one reserved accent
# (#C8362B) used only for the breach / anomalies / the verdict. Space Grotesk
# carries the personality; JetBrains Mono stamps every timecode and agent id.
apex_theme <- bslib::bs_theme(
  version      = 5,
  bg           = "#F4F3F0",
  fg           = "#16181D",
  primary      = "#C8362B",
  base_font    = bslib::font_google("Inter"),
  heading_font = bslib::font_google("Space Grotesk"),
  code_font    = bslib::font_google("JetBrains Mono"),
  "border-color"  = "#E3E1DC",
  "card-border-color" = "#E3E1DC"
)

# ---- Project website the app links back to ----------------------------------
# The "Apex" Quarto site (homepage index.qmd). Override with APEX_SITE_URL, or
# edit the default below to wherever the site is deployed.
SITE_URL <- Sys.getenv("APEX_SITE_URL",
                       unset = "https://isss-608-project-alpha.vercel.app/")

# Cache-busting version stamp for the stylesheet (so a changed apex.css is never
# served stale from the browser cache).
.css_v <- tryCatch(as.integer(file.info("www/apex.css")$mtime), error = function(e) 1L)

# ============================================================================
# UI
# ============================================================================
ui <- bslib::page_navbar(
  title = tags$a(class = "masthead", href = SITE_URL, "Apex"),
  theme = apex_theme,
  navbar_options = bslib::navbar_options(bg = "#FFFFFF", theme = "light"),
  header = tags$head(tags$link(rel = "stylesheet",
                               href = sprintf("apex.css?v=%s", .css_v))),

  bslib::nav_panel("Overview",          overviewUI("overview")),
  bslib::nav_panel("Timeline",          timelineUI("timeline")),
  bslib::nav_panel("Intent",            intentUI("intent")),
  bslib::nav_panel("Channels",          heatmapUI("heatmap")),
  bslib::nav_panel("Network",           networkUI("network")),
  bslib::nav_panel("Warnings",          indicatorsUI("indicators")),
  bslib::nav_panel("Evidence",          evidenceUI("evidence")),

  bslib::nav_spacer(),
  bslib::nav_item(
    tags$a("Project site", href = SITE_URL, class = "navlink-ext navlink-home")
  ),
  bslib::nav_item(
    tags$a("VAST MC1", href = "https://vast-challenge.github.io/2026/MC1.html",
           target = "_blank", class = "navlink-ext")
  )
)

# ============================================================================
# Server
# ============================================================================
server <- function(input, output, session) {
  timelineServer("timeline")
  intentServer("intent")
  heatmapServer("heatmap")
  networkServer("network")
  indicatorsServer("indicators")
  evidenceServer("evidence")
}

shinyApp(ui, server)
