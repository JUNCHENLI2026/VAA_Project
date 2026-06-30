# ============================================================================
# R/mod_network.R - Module 3: Network
# Directed private-message network on the crisis day.
# ============================================================================

networkUI <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Filters",
      radioButtons(
        ns("focus"), "Agent focus",
        choices = c("All" = "all", stats::setNames(agent_levels, agent_short)),
        selected = "all"
      ),
      helpText("Select one agent to isolate its direct contacts."),
      width = 280
    ),
    bslib::navset_card_tab(
      bslib::nav_panel(
        "Plot",
        tags$div(
          class = "tab-lead",
          tags$p(class = "eyebrow", "The coordination spine"),
          tags$p(HTML("On the day, a secret back-channel appears. The <span class='sig'>red</span> lines are private side chats. The thickest one, between the Lawyer and the Social Media manager, is where the leak was planned."))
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
          "Node size = messages sent. Edge width = message count. Click an edge or node to filter the table, or click a table row to highlight its edge here."
        )
      ),
      bslib::nav_panel(
        "Records",
        shinycssloaders::withSpinner(DT::DTOutput(ns("table")), color = "#C8362B")
      )
    )
  )
}

networkServer <- function(id) {
  moduleServer(id, function(input, output, session) {

    edge_summary <- reactive({
      edges |>
        dplyr::filter(phase == "crisis") |>
        dplyr::mutate(from = as.character(from), to = as.character(to)) |>
        dplyr::filter(from != to) |>
        dplyr::group_by(from, to) |>
        dplyr::summarise(
          messages = dplyr::n(),
          `side_huddle messages` = sum(channel == "side_huddle"),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          `side_huddle share` = ifelse(messages > 0, `side_huddle messages` / messages, 0),
          edge_type = dplyr::if_else(`side_huddle share` > 0.5, "side_huddle", "other"),
          key_edge = from == "legal_agent" & to == "social_media_agent",
          interpretation = dplyr::case_when(
            key_edge ~ "main Legal to Social-Mgr coordination path",
            `side_huddle share` > 0.5 ~ "mostly private side chat",
            messages >= 25 ~ "high-volume directed exchange",
            TRUE ~ "supporting directed exchange"
          )
        )
    })

    # Short labels for the circular plot so they don't run off the panel edge
    # (tooltips still use the full agent_short names).
    net_lab <- c(legal_agent = "Legal", quality_agent = "P-Trust", pr_agent = "PR",
                 social_media_agent = "Social", judge_agent = "Judge",
                 pr_intern_agent = "PR-Int", intern_agent = "Intern")

    node_summary <- reactive({
      sent <- edge_summary() |> dplyr::count(from, wt = messages, name = "sent")
      tibble::tibble(agent_id = agent_levels) |>
        dplyr::left_join(sent, by = c("agent_id" = "from")) |>
        dplyr::mutate(
          sent = tidyr::replace_na(sent, 0),
          label = agent_short[agent_id],
          plot_label = net_lab[agent_id],
          important = agent_id %in% c("legal_agent", "social_media_agent", "judge_agent")
        )
    })

    in_focus_edge <- function(es) {
      if (input$focus == "all") return(rep(TRUE, nrow(es)))
      es$from == input$focus | es$to == input$focus
    }

    # The exact edge set the table shows (focus + plot-click filters applied),
    # so a clicked table row maps back to a specific edge to highlight.
    displayed_edges <- reactive({
      te <- edge_summary()
      if (input$focus != "all") {
        te <- dplyr::filter(te, from == input$focus | to == input$focus)
      }
      sel <- input$plot_selected
      if (length(sel) && nzchar(sel)) {
        parts <- strsplit(sel, " ", fixed = TRUE)[[1]]
        if (length(parts) == 2) {
          te <- dplyr::filter(te, from == parts[1], to == parts[2])
        } else {
          te <- dplyr::filter(te, from == parts[1] | to == parts[1])
        }
      }
      dplyr::arrange(te, dplyr::desc(messages))
    })

    # The edge highlighted by a clicked table row (NULL when nothing selected).
    sel_edge <- reactive({
      row <- input$table_rows_selected
      de <- displayed_edges()
      if (is.null(row) || length(row) == 0 || row > nrow(de)) return(NULL)
      de[row, c("from", "to")]
    })

    output$plot <- ggiraph::renderGirafe({
      es <- edge_summary()

      if (nrow(es) == 0) {
        empty_plot <- ggplot2::ggplot() +
          ggplot2::annotate(
            "text", x = 0, y = 0,
            label = "No directed edges on the crisis day.",
            size = 5, colour = "#C8362B"
          ) +
          ggplot2::theme_void()

        return(ggiraph::girafe(ggobj = empty_plot, width_svg = 9, height_svg = 4))
      }

      ag <- agent_levels
      k <- length(ag)
      ang <- (seq_len(k) - 1) / k * 2 * pi
      pos <- tibble::tibble(agent_id = ag, x = cos(ang), y = sin(ang))
      nd <- node_summary() |> dplyr::left_join(pos, by = "agent_id")

      ed <- es |>
        dplyr::left_join(pos, by = c("from" = "agent_id")) |>
        dplyr::rename(x0 = x, y0 = y) |>
        dplyr::left_join(pos, by = c("to" = "agent_id")) |>
        dplyr::rename(x1 = x, y1 = y) |>
        dplyr::mutate(
          focus = in_focus_edge(es),
          tip = sprintf(
            "From: %s\nTo: %s\nMessages: %d\nPrivate side chats: %d (%.0f%%)\nWhy it matters: %s",
            agent_short[from],
            agent_short[to],
            messages,
            `side_huddle messages`,
            `side_huddle share` * 100,
            interpretation
          )
        )

      # Table -> plot highlight: when a table row is clicked, spotlight that
      # edge and its endpoints and dim everything else. Dimming (not a colour
      # overlay) works whatever the edge's own colour, so it never collides
      # with the side-chat red.
      sel <- sel_edge()
      any_selected <- !is.null(sel)
      sel_nodes <- if (any_selected) c(sel$from, sel$to) else character(0)
      ed$selected <- if (any_selected) (ed$from == sel$from & ed$to == sel$to) else FALSE
      ed$edge_alpha <- dplyr::case_when(
        any_selected &  ed$selected ~ 1,
        any_selected & !ed$selected ~ 0.07,
        ed$focus ~ 1,
        TRUE ~ 0.12
      )

      nd$focus <- if (input$focus == "all") TRUE else
        nd$agent_id == input$focus |
          nd$agent_id %in% c(es$to[es$from == input$focus], es$from[es$to == input$focus])
      nd$show_label <- (if (input$focus == "all") nd$important else nd$focus) |
        nd$agent_id %in% sel_nodes
      nd$node_alpha <- dplyr::case_when(
        any_selected &  nd$agent_id %in% sel_nodes ~ 1,
        any_selected ~ 0.18,
        nd$focus ~ 1,
        TRUE ~ 0.12
      )
      nd$tip <- sprintf(
        "Agent: %s\nCount: %d sent messages\nWhy it matters: %s",
        nd$label,
        nd$sent,
        ifelse(nd$important, "main evidence node", "supporting node")
      )

      p <- ggplot2::ggplot() +
        ggiraph::geom_curve_interactive(
          data = ed,
          ggplot2::aes(
            x = x0, y = y0, xend = x1, yend = y1,
            colour = edge_type,
            linewidth = messages,
            alpha = edge_alpha,
            tooltip = tip,
            data_id = paste(from, to)
          ),
          curvature = 0.16,
          arrow = ggplot2::arrow(length = ggplot2::unit(0.18, "cm"), type = "closed"),
          lineend = "round"
        ) +
        ggiraph::geom_point_interactive(
          data = nd,
          ggplot2::aes(x = x, y = y, size = sent, alpha = node_alpha, tooltip = tip, data_id = agent_id),
          colour = "#16181D",
          fill = "#16181D",
          shape = 21,
          stroke = 1
        ) +
        ggplot2::geom_text(
          data = dplyr::filter(nd, show_label),
          ggplot2::aes(x = x * 1.32, y = y * 1.32, label = plot_label),
          size = 3,
          family = "mono",
          fontface = "bold",
          colour = "#16181D"
        ) +
        ggplot2::scale_colour_manual(
          values = c(side_huddle = "#C8362B", other = "#A8A49C"), name = NULL,
          labels = c(side_huddle = "private side chat", other = "other message")) +
        ggplot2::scale_linewidth_continuous(range = c(0.35, 3.4), guide = "none") +
        ggplot2::scale_size_continuous(range = c(3, 12), guide = "none") +
        ggplot2::scale_alpha_identity() +
        ggplot2::coord_equal(clip = "off", xlim = c(-1.45, 1.45), ylim = c(-1.35, 1.35)) +
        ggplot2::theme_void(base_size = 12) +
        ggplot2::theme(legend.position = "top",
                       plot.margin = ggplot2::margin(8, 70, 8, 70))

      ggiraph::girafe(
        ggobj = p, width_svg = 8.5, height_svg = 7,
        options = list(
          ggiraph::opts_sizing(rescale = TRUE),
          ggiraph::opts_hover(css = "stroke:#16181D;stroke-width:2px;"),
          ggiraph::opts_selection(type = "single", only_shiny = TRUE,
                                  css = "stroke:#16181D;stroke-width:2.5px;")
        )
      )
    })

    output$table <- DT::renderDT({
      displayed_edges() |>
        dplyr::transmute(
          from = agent_short[from],
          to = agent_short[to],
          messages,
          `private side chats` = `side_huddle messages`,
          `share private` = scales::percent(`side_huddle share`, accuracy = 1),
          interpretation
        ) |>
        DT::datatable(
          rownames = FALSE,
          selection = "single",
          class = apex_dt_class("apex-summary-table"),
          options = apex_dt_options(order = list(list(2, "desc")), pageLength = 12)
        )
    })
  })
}
