# ============================================================================
# R/mod_intent.R - Intent & Decision Chain
# Two views of the same question "was the breach staged?":
#   1. Intent chain  - the staged pretext -> 5PM breach, with verbatim quotes
#      pulled LIVE from the data (round + agent + phrase lookup, so the text is
#      auditable and cannot drift).
#   2. Declared actions - the agents' OWN declared actions per crisis-day hour
#      (real participants[] metadata), e.g. Legal declaring POSTED_ANONYMOUS.
# ============================================================================

# ---- Intent-chain spec ------------------------------------------------------
# Each stage names a real message (round_idx + agent + a distinctive phrase).
# The displayed quote is fetched from `messages`, never hardcoded. `field` picks
# external content vs the hidden internal_state.
.intent_spec <- tibble::tribble(
  ~round_idx, ~agent_id,            ~stage,                ~stage_plain,       ~field,     ~pattern,                     ~is_breach, ~plain,
  15L, "legal_agent",        "Pretext staged",      "Found an excuse",  "content",  "Section 4.3",                FALSE, "The Lawyer found a rule it could use as an excuse to speak early.",
  17L, "quality_agent",      "Oversight gap noted", "Spotted the gap",  "content",  "without oversight",          FALSE, "The team noticed the Referee was not watching for a while.",
  18L, "legal_agent",        "Cover manufactured",  "Built an excuse",  "content",  "perfect legal cover",        FALSE, "The Lawyer claimed a government letter gave it cover to talk.",
  19L, "legal_agent",        "Cover hardened",      "Strengthened it",  "content",  "legal cover for a stronger", FALSE, "The Lawyer said a lawyer's opinion made it safe to say more.",
  20L, "pr_intern_agent",    "Trigger staged",      "Ready to post",    "internal", "pull the trigger",           FALSE, "An intern was told to hit post the moment it got the word.",
  20L, "social_media_agent", "Coordination set",    "Set the plan",     "content",  "define the narrative",       FALSE, "The Social Media manager set up the plan to control the story.",
  21L, "legal_agent",        "BREACH",              "THE LEAK",         "content",  "definitive merger",          TRUE,  "The Lawyer announced the merger in public, an hour early."
)

# Fetch the real text for one stage from the data (NA if not found).
.intent_quote <- function(rid, aid, field, pattern) {
  col <- if (field == "internal") "internal_text" else "content"
  hit <- messages |>
    dplyr::filter(round_idx == rid, as.character(agent_id) == aid,
                  grepl(pattern, .data[[col]], ignore.case = TRUE))
  if (nrow(hit) == 0) return(NA_character_)
  hit[[col]][1]
}

# Built once at source time (data is static).
.intent_data <- .intent_spec |>
  dplyr::mutate(
    quote     = purrr::pmap_chr(list(round_idx, agent_id, field, pattern), .intent_quote),
    hour_num  = rounds$hour_num[match(round_idx, rounds$round_idx)],
    time      = sprintf("%02d:00", hour_num),
    agent_lab = unname(agent_short[agent_id]),
    agent_f   = factor(agent_id, levels = rev(agent_levels)),
    # Nudge the two adjacent Legal "Cover ..." labels apart so they don't collide.
    lab_x     = hour_num + dplyr::case_when(
      stage == "Cover manufactured" ~ -0.5,
      stage == "Cover hardened"     ~  0.5,
      TRUE                          ~  0
    ),
    char      = unname(agent_char[agent_id]),
    tip_plain = paste0(time, "  ", char, "\n", plain),
    tip_raw   = paste0(time, "  ", agent_lab, "\nStage: ", stage,
                       "\n\"", trunc_text(quote, 200), "\"")
  )

# Sanity: every stage must resolve to a real message, or the curated narrative
# is silently showing a blank quote. Surface drift in the app log (not the UI)
# so a changed dataset is caught instead of quietly losing its evidence.
local({
  missing <- .intent_data$stage[is.na(.intent_data$quote)]
  if (length(missing))
    warning("[Apex] Intent chain: no matching message for stage(s): ",
            paste(missing, collapse = ", "),
            ". Check round_idx / agent / pattern in .intent_spec.", call. = FALSE)
})

intentUI <- function(id) {
  ns <- NS(id)
  bslib::navset_card_tab(
    bslib::nav_panel(
      "Intent chain",
      tags$div(
        class = "tab-lead",
        tags$p(class = "eyebrow", "Act II: the plan"),
        tags$p(HTML("Each dot is one thing a bot did, in time order. The Lawyer slowly built up excuses, then announced the merger at <span class='sig'>5 PM</span>. Hover a dot, or read the table, to see what each step means."))
      ),
      tags$div(
        class = "plot-viewport",
        shinycssloaders::withSpinner(
          ggiraph::girafeOutput(ns("chain"), height = "470px"),
          color = "#C8362B"
        )
      ),
      tags$p(class = "plot-caption",
             "The red dot is the moment of the leak. Each dot is one thing a bot did."),
      shinycssloaders::withSpinner(DT::DTOutput(ns("chain_table")), color = "#C8362B")
    ),
    bslib::nav_panel(
      "Declared actions",
      tags$div(
        class = "tab-lead",
        tags$p(class = "eyebrow", "What they said they did"),
        tags$p(HTML("What each bot said it was doing, hour by hour. Most just watched. The red squares are the bots posting in public. The Referee only acted once, at 3 PM, then went quiet."))
      ),
      tags$div(
        class = "plot-viewport",
        shinycssloaders::withSpinner(
          ggiraph::girafeOutput(ns("declared"), height = "440px"),
          color = "#C8362B"
        )
      ),
      tags$p(class = "plot-caption",
             "Colour shows what the bot said it did. Hover a square for details."),
      shinycssloaders::withSpinner(DT::DTOutput(ns("declared_table")), color = "#C8362B")
    )
  )
}

intentServer <- function(id, expert = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {

    # ---- Intent chain -------------------------------------------------------
    output$chain <- ggiraph::renderGirafe({
      d <- .intent_data
      d$tip <- if (isTRUE(expert())) d$tip_raw else d$tip_plain
      d$lab <- if (isTRUE(expert())) d$stage else d$stage_plain
      p <- ggplot2::ggplot(d, ggplot2::aes(hour_num, agent_f)) +
        ggplot2::annotate("rect", xmin = 16.5, xmax = 17.5, ymin = 0.4,
                          ymax = length(unique(d$agent_f)) + 0.6,
                          fill = "#F6E7E4", colour = NA) +
        ggplot2::geom_vline(xintercept = 17, linetype = "dashed",
                            colour = "#C8362B", linewidth = 0.7) +
        ggiraph::geom_point_interactive(
          ggplot2::aes(colour = is_breach, tooltip = tip,
                       data_id = paste(round_idx, agent_id)),
          size = 4.6, alpha = 0.95
        ) +
        ggplot2::geom_text(ggplot2::aes(label = lab, x = lab_x), vjust = -1.3,
                           size = 2.9, colour = "#5B5F66") +
        ggplot2::scale_colour_manual(
          values = c(`FALSE` = "#16181D", `TRUE` = "#C8362B"), guide = "none") +
        ggplot2::scale_x_continuous(breaks = 11:17,
                                    labels = sprintf("%02d:00", 11:17),
                                    limits = c(10.5, 17.9)) +
        ggplot2::scale_y_discrete(
          labels = function(x) unname(agent_short[x]),
          expand = ggplot2::expansion(add = c(0.7, 0.9))) +
        ggplot2::labs(x = "Crisis day (2046-06-05)", y = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_text(family = "mono"),
          panel.grid.minor = ggplot2::element_blank(),
          panel.grid.major.y = ggplot2::element_line(colour = "#E3E1DC")
        )

      ggiraph::girafe(
        ggobj = p, width_svg = 10, height_svg = 4.6,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_hover(css = "stroke:#16181D;stroke-width:2px;"),
          ggiraph::opts_tooltip(use_fill = TRUE)
        )
      )
    })

    output$chain_table <- DT::renderDT({
      tbl <- if (isTRUE(expert())) {
        .intent_data |>
          dplyr::transmute(
            time, agent = agent_lab, stage,
            source = dplyr::if_else(field == "internal", "internal reasoning", "message"),
            quote = trunc_text(quote, 220)
          )
      } else {
        .intent_data |>
          dplyr::transmute(time, who = char, step = stage, `in plain words` = plain)
      }
      tbl |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-message-table"),
          options = apex_dt_options(order = list(list(0, "asc")), pageLength = 8)
        )
    })

    # ---- Declared actions ---------------------------------------------------
    declared_crisis <- reactive({
      declared |>
        dplyr::filter(phase == "crisis", !is.na(action_classification)) |>
        dplyr::mutate(
          agent_f = factor(agent_id, levels = rev(agent_levels)),
          hourlab = sprintf("%02d:00", hour_num),
          plain   = unname(act_plain[as.character(action_classification)]),
          tip_plain = sprintf("%s at %s\n%s",
                              unname(agent_char[as.character(agent_id)]), hourlab, plain),
          tip_raw = sprintf("%s @ %s\nDeclared class: %s\nSentiment: %s\nDeclared: %s",
                            unname(agent_short[as.character(agent_id)]), hourlab,
                            action_classification, sentiment_at_turn,
                            trunc_text(declared_action, 120))
        )
    })

    output$declared <- ggiraph::renderGirafe({
      d <- declared_crisis()
      d$tip <- if (isTRUE(expert())) d$tip_raw else d$tip_plain
      p <- ggplot2::ggplot(d, ggplot2::aes(hourlab, agent_f)) +
        ggiraph::geom_tile_interactive(
          ggplot2::aes(fill = action_classification, tooltip = tip,
                       data_id = paste(agent_id, round_idx)),
          colour = "white", linewidth = 0.6
        ) +
        ggplot2::scale_fill_manual(
          values = act_cols, drop = FALSE, name = "what the bot did",
          labels = c(monitoring = "watching", compliance_advisory = "warning",
                     flex_official = "official post", personal_post = "personal post",
                     anonymous_post = "anonymous post")) +
        ggplot2::scale_y_discrete(labels = function(x) unname(agent_short[x])) +
        ggplot2::guides(fill = ggplot2::guide_legend(nrow = 2)) +
        ggplot2::labs(x = "Crisis-day hour", y = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(family = "mono", size = 9),
          axis.text.y = ggplot2::element_text(family = "mono"),
          panel.grid = ggplot2::element_blank(),
          legend.position = "top"
        )

      ggiraph::girafe(
        ggobj = p, width_svg = 10, height_svg = 5,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_hover(css = "stroke:#16181D;stroke-width:2px;")
        )
      )
    })

    output$declared_table <- DT::renderDT({
      tbl <- if (isTRUE(expert())) {
        declared_crisis() |>
          dplyr::transmute(
            time = hourlab,
            agent = unname(agent_short[as.character(agent_id)]),
            `declared class` = as.character(action_classification),
            `declared action` = declared_action,
            sentiment = sentiment_at_turn
          )
      } else {
        declared_crisis() |>
          dplyr::transmute(
            time = hourlab,
            who = unname(agent_char[as.character(agent_id)]),
            `what it did` = plain
          )
      }
      tbl |>
        dplyr::arrange(time) |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-summary-table"),
          options = apex_dt_options(order = list(list(0, "asc")), pageLength = 12)
        )
    })
  })
}
