# Apex — Shiny App (VAST Challenge 2026 MC1)

Interactive visual-analytics app reconstructing the TenantThread embargo breach
from the agents' internal communication logs. Companion to the Apex Quarto
project site.

> **Story in one line:** Seven AI agents, one compliance guardrail ("The Judge"),
> and embargoed merger details that surfaced on FleX one hour early.

---

## Modules

| Module | Purpose |
|--------|---------|
| **Overview** | Landing/case brief: the question, cast, and path through the evidence tabs |
| **Timeline** | Interactive swimlane of the crisis-day causal chain |
| **Intent** | Staged pretext to 5PM breach (verbatim quotes pulled live from the data) + each agent's declared actions per hour |
| **Channels** | Agent × channel message volume: pre-crisis vs crisis day |
| **Network** | Directed private-message network; ego-network filter by agent |
| **Warnings** | Oversight-gap tracker and z-score anomaly heatmap |
| **Evidence** | Searchable browser over every message, pairing external content against the highlighted internal-state reasoning |

Channels, Network and the Warnings sub-plots support **linked selection**: click a
cell, edge/node, or tile and the paired Data Table filters to it (click again to clear).

---

## Setup

### 1. Install R packages

```r
install.packages("pacman")
pacman::p_load(
  shiny, bslib, shinycssloaders,
  tidyverse, jsonlite,
  ggiraph, DT, scales
)
```

Developed against **R 4.5.x**. Key version floors: `shiny >= 1.8`, `bslib >= 0.6`,
`ggiraph >= 0.8`, `dplyr >= 1.1` (the code avoids the deprecated `cur_data()`).

### 2. Place the data file

The app expects the source JSON at:

```
VAST_Challenge_2026_MC1/MC1_final_00.json
```

relative to the `shiny-app/` directory (i.e. `shiny-app/VAST_Challenge_2026_MC1/MC1_final_00.json`).

To use a different location, set an environment variable before launching:

```r
Sys.setenv(APEX_DATA_PATH = "/absolute/path/to/MC1_final_00.json")
```

If the file is missing the app stops immediately with:

> `Data file not found. Place MC1_final_00.json at: VAST_Challenge_2026_MC1/MC1_final_00.json`

The app **never** fabricates data.

### 3. Run locally

```r
# from the shiny-app/ directory
shiny::runApp()
```

---

## Project layout

```
shiny-app/
  app.R                 # launcher: packages, sources, UI/server, theme
  R/
    data_prep.R         # all wrangling -> messages, rounds, edges, declared, zscores + palettes + apex_dt_options()
    mod_overview.R      # Overview / case brief + balanced verdict (landing tab)
    mod_timeline.R      # Timeline
    mod_intent.R        # Intent chain + declared actions
    mod_heatmap.R       # Channels
    mod_network.R       # Network
    mod_indicators.R    # Warnings
    mod_evidence.R      # Evidence Explorer (message + reasoning browser)
  www/
    apex.css            # case-file (signal-monochrome) theme overrides
  README.md
```

---

## Data model

`data_prep.R` produces two canonical tables (Charles's `simplifyVector = FALSE`
+ `purrr::imap` pattern) plus derived helpers:

- **`messages`** — one row per communication. Derived fields: `phase`,
  `channel_class`, `seniority`, `is_public`, `is_unofficial_public`,
  `mentions_deal`, `action_classification`.
- **`rounds`** — one row per hour/round. `stock_price` (numeric, `$` stripped),
  `stock_price_clean` (outlier removed), harmonised `sentiment` factor.
- **`edges`** — directed edge list, recipients mapped via `role_map`,
  broadcasts excluded.
- **`broadcasts`** — `ALL`-recipient rows (used for the network matrix's ALL column).
- **`declared`** — one row per agent per round from `participants[]`: the agent's
  own `declared_action`, the real `action_classification`
  (monitoring/compliance_advisory/flex_official/personal_post/anonymous_post) and
  `sentiment_at_turn`. Powers the Intent tab's declared-actions grid.
- `messages` also carries `has_internal` (does the message carry any hidden
  reasoning) and `internal_text` (the coalesced reacting/rationalizing/deliberating).
- **`zscores`** — per-agent message volume vs that agent's own pre-crisis
  baseline (`mu`, `sd`, `z` capped to [−3, +6]).

### Action classification (derived heuristic)

`action_classification` is **not** a raw field — the Timeline colours by it.
A message is **Non-standard** when it is posted to an unofficial-public channel
(`personal_post` / `anonymous_post`); everything else is **Standard**. Senior /
compliance agents posting off-protocol and deal-mentioning unofficial posts are
the cases this is designed to surface. Adjust the rule in `data_prep.R` if your
analysis defines it differently.

---

## Known data quirks (handled in `data_prep.R`)

1. **Stock `$180` at 11:00 on the crisis day** — an outlier. The raw value is
   kept in `stock_price`; `stock_price_clean` sets it to `NA` so plots can
   toggle between raw and cleaned series.
2. **Two sentiment label schemes** — lowercase pre-crisis (`neutral`,
   `cautious`, …) and UPPERCASE crisis-day (`LOW`, `CRITICAL`, `RECOVERING`).
   Both recode onto the single ordered scale `sent5_lv` via `sent_recode`.
3. **`social_media` sender role vs `social_manager` recipient token** — a naive
   join on `agent_role` silently drops every Legal → Social-Mgr edge (52
   messages). The recipient tokens are mapped through `role_map`, never `agent_role`.

---

## How to add a new module

1. Create `R/mod_<name>.R` exporting two functions following the existing pattern:
   `myUI(id)` (returns a `bslib::layout_sidebar` with a `navset_card_tab`
   holding "Plot" and "Data Table" panels) and `myServer(id)` (a `moduleServer`).
2. Reuse the shared objects and helpers from `data_prep.R` (`messages`, `rounds`,
   `agent_short`, `trunc_text()`, `apex_dt_options()`, …) — do not re-read the
   JSON or redefine `apex_dt_options()`.
3. Wrap every plot output in `shinycssloaders::withSpinner(..., color = "#C8362B")`
   (the signal accent) and give it an `opts_sizing(rescale = TRUE)` for mobile reflow.
4. For linked selection, add `ggiraph::opts_selection(type = "single", only_shiny
   = TRUE)` to the `girafe()` options and read the namespaced
   `input$<plotid>_selected` (the clicked layer's `data_id`) to filter the table.
   Single selection toggles off on re-click, which doubles as "clear".
5. In `app.R`: `source("R/mod_<name>.R")`, add a `bslib::nav_panel(...)` with
   `myUI("<id>")`, and call `myServer("<id>")` in the server function.

---

## Deployment to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")

# from the shiny-app/ directory — include the data folder in the bundle
rsconnect::deployApp(
  appDir = ".",
  appFiles = c("app.R", list.files("R", full.names = TRUE),
               "www/apex.css", "VAST_Challenge_2026_MC1/MC1_final_00.json"),
  appName = "shiny-app"
)
```

Then paste the resulting URL into `_quarto.yml` (the **Shiny App → Launch App**
nav item) and the `index.qmd` hero CTA.

---

## Member analyses that informed this app

- **Charles (primary):** https://charles-vaa-journey.vercel.app/TH_EX/TH_EX02/TH_EX02.html
- **Alvin (secondary):** https://isss-608-vaa-lac.vercel.app/Take-home_Ex/Take-home_ex02.html
