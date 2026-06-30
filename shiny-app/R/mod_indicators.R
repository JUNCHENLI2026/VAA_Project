# ============================================================================
# R/mod_indicators.R - Module 4: Warnings
# Oversight gap and z-score anomaly heatmap.
# ============================================================================

indicatorsUI <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Filters",
      radioButtons(
        ns("phase"), "Scope",
        choices = c("All rounds" = "all", "Crisis day only" = "crisis"),
        selected = "all"
      ),
      helpText("Start with all rounds to see the earlier warning signs."),
      width = 280
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Was anyone watching",
        tags$div(
          class = "tab-lead",
          tags$p(class = "eyebrow", "The gap"),
          tags$p(HTML("Rule-breaking posts climb while the Referee goes quiet. Where the bars rise and the strip turns pale, <span class='sig'>no one was watching</span>."))
        ),
        tags$div(
          class = "plot-viewport",
          shinycssloaders::withSpinner(
            ggiraph::girafeOutput(ns("gap"), height = "460px"),
            color = "#C8362B"
          )
        ),
        tags$p(
          class = "plot-caption",
          "Strip: dark = the Referee said something that round; pale = silent. Bars = rule-breaking posts. Click a bar to filter the table."
        ),
        shinycssloaders::withSpinner(DT::DTOutput(ns("gap_table")), color = "#C8362B")
      ),
      bslib::nav_panel(
        "Unusually busy",
        tags$div(
          class = "tab-lead",
          tags$p(class = "eyebrow", "The spike"),
          tags$p(HTML("Each bot compared to how busy it <i>normally</i> is. The red squares and the <span class='sig'>x</span> marks show it was way busier than usual, just before the leak."))
        ),
        tags$div(
          class = "plot-viewport",
          shinycssloaders::withSpinner(
            ggiraph::girafeOutput(ns("z"), height = "460px"),
            color = "#C8362B"
          )
        ),
        tags$p(
          class = "plot-caption",
          "Redder = busier than normal for that bot. x = very unusual. Click a square to filter the table."
        ),
        shinycssloaders::withSpinner(DT::DTOutput(ns("z_table")), color = "#C8362B")
      ),
    )
  )
}

indicatorsServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    scoped_rounds <- reactive({
      r <- rounds
      if (input$phase == "crisis") r <- dplyr::filter(r, phase == "crisis")
      r
    })

    oversight_data <- reactive({
      judge_active <- messages |>
        dplyr::filter(agent_id == "judge_agent") |>
        dplyr::count(round_idx, name = "judge_messages")

      unoff <- messages |>
        dplyr::filter(is_unofficial_public, seniority %in% c("senior", "compliance")) |>
        dplyr::count(round_idx, name = "unofficial_public_posts")

      scoped_rounds() |>
        dplyr::left_join(judge_active, by = "round_idx") |>
        dplyr::left_join(unoff, by = "round_idx") |>
        dplyr::mutate(
          judge_messages = tidyr::replace_na(judge_messages, 0L),
          unofficial_public_posts = tidyr::replace_na(unofficial_public_posts, 0L),
          judge_active = judge_messages > 0,
          tick = dplyr::if_else(phase == "crisis", hour, as.character(round_idx)),
          event_marker = dplyr::case_when(
            round_idx == 8 ~ "@Elena incident",
            round_idx == 17 ~ "1 PM oversight gap",
            round_idx == 21 ~ "5 PM breach",
            TRUE ~ ""
          ),
          tip = sprintf(
            "Round: %d\nTime: %s\nCount: %d unofficial-public posts\nJudge messages: %d\nWhy it matters: %s",
            round_idx,
            hour,
            unofficial_public_posts,
            judge_messages,
            ifelse(unofficial_public_posts > 0 & !judge_active,
                   "posting rose while the Judge was silent",
                   "oversight/activity comparison point")
          )
        )
    })

    output$gap <- ggiraph::renderGirafe({
      base <- oversight_data()
      ymax <- max(base$unofficial_public_posts, 1)
      strip_y <- -ymax * 0.12

      p <- ggplot2::ggplot(base, ggplot2::aes(x = factor(round_idx))) +
        ggiraph::geom_col_interactive(
          ggplot2::aes(y = unofficial_public_posts, tooltip = tip, data_id = round_idx),
          fill = "#C8362B",
          width = 0.7
        ) +
        ggplot2::geom_tile(
          ggplot2::aes(y = strip_y, fill = judge_active),
          height = ymax * 0.16
        ) +
        ggplot2::scale_fill_manual(
          values = c(`TRUE` = "#16181D", `FALSE` = "#DAD7D1"),
          labels = c(`TRUE` = "Judge active", `FALSE` = "Judge silent"),
          name = NULL
        ) +
        ggplot2::scale_x_discrete(labels = stats::setNames(base$tick, base$round_idx)) +
        ggplot2::labs(x = "Round", y = "Unofficial-public posts") +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, family = "mono", size = 8),
          legend.position = "top"
        )

      anns <- base |> dplyr::filter(event_marker != "")
      if (nrow(anns) > 0) {
        anns$x <- match(anns$round_idx, base$round_idx)
        p <- p +
          ggplot2::geom_vline(
            data = anns,
            ggplot2::aes(xintercept = x),
            linetype = "dashed",
            colour = "#16181D",
            linewidth = 0.5
          ) +
          ggplot2::geom_text(
            data = anns,
            ggplot2::aes(x = x, y = ymax, label = event_marker),
            angle = 90,
            vjust = -0.3,
            hjust = 1,
            size = 2.8,
            colour = "#16181D"
          )
      }

      ggiraph::girafe(
        ggobj = p,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_selection(type = "single", only_shiny = TRUE,
                                  css = "stroke:#16181D;stroke-width:2.5px;")
        )
      )
    })

    output$gap_table <- DT::renderDT({
      tbl <- oversight_data() |>
        dplyr::transmute(
          round = round_idx,
          time = hour,
          `Referee messages` = judge_messages,
          `rule-breaking posts` = unofficial_public_posts,
          `what happened` = event_marker
        )

      # Linked selection: clicking a bar (data_id = round_idx) filters to that round.
      sel <- input$gap_selected
      if (length(sel) && nzchar(sel)) {
        tbl <- dplyr::filter(tbl, round == suppressWarnings(as.integer(sel)))
      }

      tbl |>
        dplyr::arrange(round) |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-summary-table"),
          options = apex_dt_options(order = list(list(0, "asc")), pageLength = 8)
        )
    })

    z_data <- reactive({
      z <- zscores
      if (input$phase == "crisis") {
        z <- dplyr::filter(z, round_idx %in% rounds$round_idx[rounds$phase == "crisis"])
      }
      z |>
        dplyr::left_join(dplyr::select(rounds, round_idx, time = hour), by = "round_idx") |>
        dplyr::mutate(
          agent_id = factor(agent_id, levels = rev(agent_levels)),
          flag = z > 2,
          tip = sprintf(
            "Round: %d\nTime: %s\nAgent: %s\nCount: %d\nBaseline mean: %.1f\nz-score: %.2f\nWhy it matters: %s",
            round_idx,
            time,
            agent_short[as.character(agent_id)],
            n,
            mu,
            z,
            ifelse(flag, "above the warning threshold", "within or below warning range")
          )
        )
    })

    output$z <- ggiraph::renderGirafe({
      z <- z_data()
      ylabs <- agent_short[rev(agent_levels)]
      crisis_idx <- sort(unique(rounds$round_idx[rounds$phase == "crisis"]))

      p <- ggplot2::ggplot(z, ggplot2::aes(x = factor(round_idx), y = agent_id)) +
        ggiraph::geom_tile_interactive(
          ggplot2::aes(fill = z, tooltip = tip, data_id = paste(agent_id, round_idx)),
          colour = "white",
          linewidth = 0.3
        ) +
        ggplot2::geom_text(
          data = dplyr::filter(z, flag),
          ggplot2::aes(label = "x"),
          size = 3,
          colour = "#16181D"
        ) +
        ggplot2::scale_fill_gradient2(
          low = "#5B5F66",
          mid = "white",
          high = "#C8362B",
          midpoint = 0,
          limits = c(-3, 6),
          name = "how unusual"
        ) +
        ggplot2::scale_y_discrete(labels = ylabs) +
        ggplot2::labs(x = "Round", y = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, family = "mono", size = 8),
          axis.text.y = ggplot2::element_text(family = "mono"),
          panel.grid = ggplot2::element_blank()
        )

      if (length(crisis_idx) > 0 && input$phase != "crisis") {
        all_idx <- sort(unique(z$round_idx))
        xmin <- match(min(crisis_idx), all_idx) - 0.5
        xmax <- match(max(crisis_idx), all_idx) + 0.5
        p <- p +
          ggplot2::annotate(
            "rect", xmin = xmin, xmax = xmax,
            ymin = 0.5, ymax = length(agent_levels) + 0.5,
            fill = NA, colour = "#C8362B", linetype = "dashed", linewidth = 0.9
          )
      }

      ggiraph::girafe(
        ggobj = p,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_selection(type = "single", only_shiny = TRUE,
                                  css = "stroke:#16181D;stroke-width:2.5px;")
        )
      )
    })

    output$z_table <- DT::renderDT({
      tbl <- z_data() |>
        dplyr::transmute(
          round = round_idx,
          agent = unname(agent_short[as.character(agent_id)]),
          messages = n,
          `normal level` = round(mu, 2),
          `how unusual` = round(z, 2),
          flag = ifelse(flag, "very unusual", "")
        )

      # Linked selection: clicking a tile (data_id = "agent_id round_idx")
      # filters to that round, across agents.
      sel <- input$z_selected
      if (length(sel) && nzchar(sel)) {
        parts <- strsplit(sel, " ", fixed = TRUE)[[1]]
        sel_round <- suppressWarnings(as.integer(parts[length(parts)]))
        tbl <- dplyr::filter(tbl, round == sel_round)
      }

      tbl |>
        dplyr::arrange(dplyr::desc(`how unusual`)) |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-summary-table"),
          options = apex_dt_options(order = list(list(4, "desc")), pageLength = 10)
        )
    })

  })
}
