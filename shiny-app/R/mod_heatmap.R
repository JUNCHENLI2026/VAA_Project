# ============================================================================
# R/mod_heatmap.R - Module 2: Channels
# Agent x channel message volume: pre-crisis vs crisis day.
# ============================================================================

# Identify the agent x channel signal once, so the delta and single-phase
# tables don't each re-encode the same (fragile) agent/channel literals. The
# caller turns the signal into a context-appropriate sentence.
.chan_signal <- function(agent_id, channel) dplyr::case_when(
  agent_id == "legal_agent"        & channel == "anonymous_post" ~ "legal_breach",
  agent_id == "social_media_agent" & channel == "personal_post"  ~ "social_shift",
  channel %in% c("personal_post", "anonymous_post")              ~ "unofficial",
  TRUE                                                            ~ "other"
)

heatmapUI <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Filters",
      radioButtons(
        ns("phase"), "When",
        choices = c(
          "Before the day" = "pre-crisis",
          "The day" = "crisis",
          "Both (side by side)" = "both"
        ),
        selected = "both"
      ),
      helpText("The default shows before and during, side by side."),
      width = 280
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Plot",
        tags$div(
          class = "tab-lead",
          tags$p(class = "eyebrow", "Normal, then the day"),
          tags$p(HTML("For two weeks the senior bots only talked inside the company. On the day, the Lawyer starts posting from an anonymous account and the Social Media manager from a personal one, accounts they had <span class='sig'>never</span> used before."))
        ),
        tags$div(
          class = "plot-viewport",
          shinycssloaders::withSpinner(
            ggiraph::girafeOutput(ns("plot"), height = "560px"),
            color = "#C8362B"
          )
        ),
        tags$p(
          class = "plot-caption",
          "Darker = more messages. Dashed box = the senior bots' off-the-record public accounts. Click a cell to filter the table."
        )
      ),
      bslib::nav_panel(
        "Records",
        shinycssloaders::withSpinner(DT::DTOutput(ns("table")), color = "#C8362B")
      )
    )
  )
}

heatmapServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    agg <- reactive({
      df <- messages
      if (input$phase != "both") df <- dplyr::filter(df, phase == input$phase)

      df |>
        dplyr::count(agent_id, channel, phase, name = "n") |>
        tidyr::complete(
          agent_id = agent_levels,
          channel = chan_levels,
          phase = if (input$phase == "both") c("pre-crisis", "crisis") else input$phase,
          fill = list(n = 0)
        ) |>
        dplyr::mutate(
          agent_id = factor(agent_id, levels = rev(agent_levels)),
          agent_label = agent_short[as.character(agent_id)],
          channel = factor(channel, levels = chan_levels),
          in_breach = (agent_id %in% c("legal_agent", "quality_agent", "pr_agent",
                                        "social_media_agent", "judge_agent")) &
            channel %in% c("personal_post", "anonymous_post"),
          tip = sprintf(
            "Agent: %s\nChannel: %s\nPhase: %s\nCount: %d\nWhy it matters: %s",
            agent_short[as.character(agent_id)],
            channel,
            phase,
            n,
            ifelse(in_breach & n > 0,
                   "senior/compliance unofficial-public activity",
                   "baseline channel use for comparison")
          )
        )
    })

    channel_delta <- reactive({
      messages |>
        dplyr::count(agent_id, channel, phase, name = "n") |>
        tidyr::complete(
          agent_id = agent_levels,
          channel = chan_levels,
          phase = c("pre-crisis", "crisis"),
          fill = list(n = 0)
        ) |>
        tidyr::pivot_wider(names_from = phase, values_from = n, values_fill = 0) |>
        dplyr::mutate(
          change = crisis - `pre-crisis`,
          signal = .chan_signal(agent_id, channel),
          interpretation = dplyr::case_when(
            signal == "legal_breach" & change > 0 ~ "main Legal breach signal",
            signal == "social_shift" & change > 0 ~ "main Social-Mgr public shift",
            signal == "unofficial"   & change > 0 ~ "unofficial-public increase",
            change > 0 ~ "increased on crisis day",
            change < 0 ~ "lower on crisis day",
            TRUE ~ "no change"
          ),
          agent = agent_short[as.character(agent_id)]
        ) |>
        dplyr::transmute(
          agent,
          channel = unname(chan_plain[as.character(channel)]),
          `pre-crisis` = `pre-crisis`,
          `crisis day` = crisis,
          change,
          interpretation
        ) |>
        dplyr::arrange(dplyr::desc(change), agent, channel)
    })

    channel_phase_counts <- reactive({
      messages |>
        dplyr::filter(phase == input$phase) |>
        dplyr::count(agent_id, channel, name = "messages") |>
        tidyr::complete(
          agent_id = agent_levels,
          channel = chan_levels,
          fill = list(messages = 0)
        ) |>
        dplyr::mutate(
          agent = agent_short[as.character(agent_id)],
          signal = .chan_signal(agent_id, channel),
          interpretation = dplyr::case_when(
            input$phase == "crisis" & signal == "legal_breach" & messages > 0 ~ "main Legal breach signal",
            input$phase == "crisis" & signal == "social_shift" & messages > 0 ~ "main Social-Mgr public shift",
            signal == "unofficial" & messages > 0 ~ "unofficial-public use",
            messages > 0 ~ "active channel",
            TRUE ~ "no messages"
          )
        ) |>
        dplyr::transmute(
          agent,
          channel = unname(chan_plain[as.character(channel)]),
          phase = input$phase,
          messages,
          interpretation
        ) |>
        dplyr::arrange(dplyr::desc(messages), agent, channel)
    })

    output$plot <- ggiraph::renderGirafe({
      d <- agg()
      ylabs <- agent_short[rev(agent_levels)]

      p <- ggplot2::ggplot(d, ggplot2::aes(x = channel, y = agent_id)) +
        ggiraph::geom_tile_interactive(
          ggplot2::aes(fill = pmin(n, 40), tooltip = tip, data_id = paste(agent_id, channel, phase)),
          colour = "white", linewidth = 0.4
        ) +
        ggplot2::geom_text(
          ggplot2::aes(label = ifelse(n > 0, n, ""), fontface = ifelse(in_breach & n > 0, "bold", "plain")),
          size = 3.1,
          colour = ifelse(d$n > 28, "white", "#16181D")
        ) +
        ggplot2::scale_fill_gradient(low = "#F4F3F0", high = "#C8362B", limits = c(0, 40), name = "messages") +
        ggplot2::scale_y_discrete(labels = ylabs) +
        ggplot2::scale_x_discrete(labels = function(x) unname(chan_plain[x])) +
        ggplot2::labs(x = NULL, y = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(angle = 35, hjust = 1, family = "mono", size = 9),
          axis.text.y = ggplot2::element_text(family = "mono"),
          panel.grid = ggplot2::element_blank()
        )

      if (input$phase == "both") p <- p + ggplot2::facet_wrap(~ phase)

      senior_rows <- which(rev(agent_levels) %in%
        c("legal_agent", "quality_agent", "pr_agent", "social_media_agent", "judge_agent"))
      unoff_cols <- which(chan_levels %in% c("personal_post", "anonymous_post"))
      p <- p + ggplot2::annotate(
        "rect",
        xmin = min(unoff_cols) - 0.5,
        xmax = max(unoff_cols) + 0.5,
        ymin = min(senior_rows) - 0.5,
        ymax = max(senior_rows) + 0.5,
        fill = NA,
        colour = "#5B5F66",
        linetype = "dashed",
        linewidth = 0.75
      )

      ggiraph::girafe(
        ggobj = p,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_hover(css = "stroke:#C8362B;stroke-width:2px;"),
          ggiraph::opts_selection(type = "single", only_shiny = TRUE,
                                  css = "stroke:#16181D;stroke-width:2.5px;")
        )
      )
    })

    output$table <- DT::renderDT({
      table_data <- if (input$phase == "both") {
        channel_delta()
      } else {
        channel_phase_counts()
      }

      # Linked selection: clicking a heatmap cell filters this table to that
      # agent x channel. The tile data_id is "agent_id channel phase" (raw
      # codes); the table columns hold the plain agent / channel labels, so map
      # the clicked codes through the same lookups before comparing.
      sel <- input$plot_selected
      if (length(sel) && nzchar(sel)) {
        parts <- strsplit(sel, " ", fixed = TRUE)[[1]]
        sel_agent   <- unname(agent_short[parts[1]])
        sel_channel <- unname(chan_plain[parts[2]])
        table_data <- dplyr::filter(table_data, agent == sel_agent, channel == sel_channel)
      }

      sort_col <- if (input$phase == "both") 4 else 3

      table_data |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-summary-table"),
          options = apex_dt_options(order = list(list(sort_col, "desc")), pageLength = 12)
        )
    })
  })
}
