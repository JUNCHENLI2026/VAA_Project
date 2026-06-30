# ============================================================================
# R/mod_timeline.R - Module 1: Timeline
# Horizontal swimlane reconstruction of the crisis-day causal chain.
# ============================================================================

timelineUI <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Filters",
      radioButtons(
        ns("scope"), "Show",
        choices = c(
          "All moments" = "all",
          "The leak only" = "breach",
          "The watching gaps" = "oversight"
        ),
        selected = "all"
      ),
      sliderInput(
        ns("hours"), "Hour window",
        min = 9, max = 18, value = c(9, 18), step = 1,
        ticks = FALSE, post = ":00", sep = ""
      ),
      helpText("Drag the slider to scrub the crisis day. This changes both the chart and the table."),
      width = 280
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Plot",
        tags$div(
          class = "tab-lead",
          tags$p(class = "eyebrow", "Act I: the day"),
          tags$p(HTML("Read left to right: a sneaky early post, then no one watching, then secret planning, and the <span class='sig'>5 PM</span> leak, an hour before the rule lifts."))
        ),
        tags$div(
          class = "plot-viewport",
          shinycssloaders::withSpinner(
            ggiraph::girafeOutput(ns("plot"), height = "540px"),
            color = "#C8362B"
          )
        ),
        tags$p(
          class = "plot-caption",
          "Each marker is a specific evidence checkpoint. Hover for the count and why it matters."
        )
      ),
      bslib::nav_panel(
        "Records",
        shinycssloaders::withSpinner(DT::DTOutput(ns("table")), color = "#C8362B")
      )
    )
  )
}

timelineServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    crisis <- reactive({
      base <- messages |>
        dplyr::filter(phase == "crisis") |>
        dplyr::mutate(agent_id = factor(agent_id, levels = rev(agent_levels)))

      if (input$scope == "breach") {
        base <- base |>
          dplyr::filter(
            round_idx %in% c(20, 21, 22),
            agent_id %in% c("legal_agent", "social_media_agent"),
            mentions_deal | is_unofficial_public | channel == "side_huddle"
          )
      } else if (input$scope == "oversight") {
        base <- base |>
          dplyr::filter(
            round_idx %in% c(17, 21) |
              agent_id == "judge_agent" |
              is_unofficial_public
          )
      }

      base
    })

    # Hour-window scrubber: narrows both the chart and the table to the
    # selected slice of the crisis day (messages carry the round's hour_num).
    crisis_windowed <- reactive({
      crisis() |>
        dplyr::filter(hour_num >= input$hours[1], hour_num <= input$hours[2])
    })

    # Declarative checkpoint spec. Each entry carries its own count predicate
    # (evaluated against the data, so counts can't drift from a hardcoded
    # number), its tooltip metadata, and its label offsets. `source` picks the
    # data the count runs on: "scoped" respects the evidence-focus filter,
    # "all" always uses the full crisis day (judge silence and the post-embargo
    # contrast must be measured against everything, not the filtered subset).
    timeline_spec <- list(
      list(hour = 9,  event = "The Lawyer posts anonymously",
           status = "Warning", source = "scoped", count_kind = "messages",
           pred = function(df) dplyr::filter(
             df, hour_num == 9, agent_id == "legal_agent", channel == "anonymous_post"),
           channel_path = "the Lawyer / anonymous account", agent = "the Lawyer",
           why = "It was already using a sneaky account early in the day.",
           x_off = 0.55, y_label = 0.72),
      list(hour = 13, event = "No one watching",
           status = "Warning", source = "all", count_kind = "judge",
           pred = function(df) dplyr::filter(df, hour_num == 13, agent_id == "judge_agent"),
           channel_path = "Referee messages", agent = "the Referee",
           why = "The Referee said nothing at 1 PM, so no one was checking.",
           x_off = 0, y_label = 1.31),
      list(hour = 16, event = "Secret planning",
           status = "Coordination", source = "scoped", count_kind = "messages",
           pred = function(df) dplyr::filter(
             df, hour_num == 16, agent_id %in% c("legal_agent", "social_media_agent"),
             channel == "side_huddle", mentions_deal),
           channel_path = "the Lawyer + the Social Media manager / private side chat",
           agent = "the Lawyer + the Social Media manager",
           why = "They planned the release in a private chat, just before the leak.",
           x_off = -0.35, y_label = 0.72),
      list(hour = 17, event = "The leak: merger made public",
           status = "Breach", source = "scoped", count_kind = "messages",
           pred = function(df) dplyr::filter(
             df, hour_num == 17, agent_id %in% c("legal_agent", "social_media_agent"),
             is_unofficial_public, mentions_deal),
           channel_path = "the Lawyer + the Social Media manager / personal + anonymous accounts",
           agent = "the Lawyer + the Social Media manager",
           why = "They announced the merger in public, an hour before it was allowed.",
           x_off = -0.35, y_label = 1.31),
      list(hour = 18, event = "Rule lifts (6 PM)",
           status = "Context", source = "all", count_kind = "messages",
           pred = function(df) dplyr::filter(
             df, hour_num == 18, agent_id %in% c("legal_agent", "social_media_agent"),
             is_unofficial_public, mentions_deal),
           channel_path = "public posts after 6 PM", agent = "the Lawyer + the Social Media manager",
           why = "For comparison: posting keeps going after the rule lifts at 6 PM.",
           x_off = 0.15, y_label = 0.72)
    )

    event_sequence <- reactive({
      d_all <- messages |> dplyr::filter(phase == "crisis")
      d     <- crisis()

      msg_label <- function(n) paste(n, ifelse(n == 1, "message", "messages"))

      # Crisis-day hour -> round_idx, derived from the data (no magic lookup).
      hour_round <- rounds |>
        dplyr::filter(phase == "crisis") |>
        dplyr::select(hour_num, round_idx)

      ev <- purrr::map_dfr(timeline_spec, function(s) {
        src <- if (s$source == "all") d_all else d
        tibble::tibble(
          hour_num     = s$hour,
          time         = sprintf("%02d:00", s$hour),
          event        = s$event,
          status       = s$status,
          count        = nrow(s$pred(src)),
          round_idx    = hour_round$round_idx[match(s$hour, hour_round$hour_num)],
          channel_path = s$channel_path,
          agent_tip    = s$agent,
          why          = s$why,
          count_kind   = s$count_kind,
          x_label      = s$hour + s$x_off,
          y_label      = s$y_label
        )
      })

      if (input$scope == "breach") {
        ev <- ev |>
          dplyr::filter(status %in% c("Coordination", "Breach", "Context"))
      } else if (input$scope == "oversight") {
        # The watching gaps: the 13:00 no-referee moment and the 17:00 leak.
        # Filter by hour so it survives event-label renames.
        ev <- ev |> dplyr::filter(hour_num %in% c(13, 17))
      }

      # Respect the hour-window scrubber.
      ev <- ev |>
        dplyr::filter(hour_num >= input$hours[1], hour_num <= input$hours[2])

      ev |>
        dplyr::mutate(
          count_label = dplyr::if_else(count_kind == "judge",
                                       paste0(count, " Referee messages"),
                                       msg_label(count)),
          label = paste0(time, "\n", event, "\n", count_label),
          tip = sprintf(
            "Time: %s\nRound: %s\nAgent: %s\nChannel: %s\nCount: %d\nMessage excerpt: %s\nWhy it matters: %s",
            time, round_idx, agent_tip, channel_path, count, event, why
          )
        )
    })

    output$plot <- ggiraph::renderGirafe({
      d <- event_sequence()
      if (nrow(d) == 0) {
        empty_plot <- ggplot2::ggplot() +
          ggplot2::annotate(
            "text", x = 0, y = 0,
            label = "No messages match the current filters.",
            size = 5, colour = "#C8362B"
          ) +
          ggplot2::theme_void()

        return(ggiraph::girafe(ggobj = empty_plot, width_svg = 9, height_svg = 4))
      }

      p <- ggplot2::ggplot(d, ggplot2::aes(x = hour_num, y = 1)) +
        ggplot2::annotate(
          "rect", xmin = 17, xmax = 18, ymin = 0.68, ymax = 1.33,
          fill = "#F6E7E4", colour = NA
        ) +
        ggplot2::annotate(
          "segment", x = 9, xend = 18, y = 1, yend = 1,
          colour = "#E3E1DC", linewidth = 1.1
        ) +
        ggplot2::geom_vline(
          xintercept = 17,
          linetype = "dashed",
          colour = SIGNAL,
          linewidth = 0.8
        ) +
        ggiraph::geom_point_interactive(
          ggplot2::aes(
            fill = status,
            size = pmax(count, 1),
            tooltip = tip,
            data_id = event
          ),
          shape = 21,
          alpha = 0.96,
          stroke = 1,
          colour = INK,
        ) +
        ggplot2::geom_text(
          ggplot2::aes(
            label = label,
            x = x_label,
            y = y_label
          ),
          size = 3,
          lineheight = 0.94,
          colour = INK
        ) +
        ggplot2::scale_fill_manual(
          values = c(Warning = GRAPHITE, Coordination = INK,
                     Breach = SIGNAL, Context = MUTE),
          labels = c(Warning = "warning sign", Coordination = "secret planning",
                     Breach = "the leak", Context = "after"),
          name = NULL
        ) +
        ggplot2::scale_size_continuous(range = c(5, 14), guide = "none") +
        ggplot2::scale_x_continuous(
          breaks = seq(input$hours[1], input$hours[2]),
          labels = function(b) sprintf("%02d:00", b)
        ) +
        ggplot2::coord_cartesian(
          xlim = c(input$hours[1] - 0.5, input$hours[2] + 0.65),
          ylim = c(0.55, 1.42), clip = "off"
        ) +
        ggplot2::labs(x = "Crisis day (2046-06-05)", y = NULL) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          axis.text.y = ggplot2::element_blank(),
          axis.ticks.y = ggplot2::element_blank(),
          panel.grid.major.y = ggplot2::element_blank(),
          panel.grid.minor = ggplot2::element_blank(),
          legend.position = "top",
          plot.margin = ggplot2::margin(10, 30, 24, 30)
        )

      ggiraph::girafe(
        ggobj = p,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_tooltip(use_fill = TRUE),
          ggiraph::opts_hover(css = "stroke:#16181D;stroke-width:2px;")
        )
      )
    })

    output$table <- DT::renderDT({
      crisis_windowed() |>
        dplyr::transmute(
          round = round_idx,
          time = hour,
          who = unname(agent_char[as.character(agent_id)]),
          `posted where` = unname(chan_plain[as.character(channel)]),
          `about the merger` = ifelse(mentions_deal, "yes", "no"),
          message = trunc_text(content, 120),
          `secretly thinking` = trunc_text(deliberating, 120)
        ) |>
        dplyr::arrange(time, who) |>
        DT::datatable(
          rownames = FALSE,
          class = apex_dt_class("apex-message-table"),
          options = apex_dt_options(order = list(list(1, "asc"), list(2, "asc")), pageLength = 12)
        )
    })
  })
}
