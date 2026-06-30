# ============================================================================
# R/mod_evidence.R - Evidence Explorer
# Searchable, filterable browser over every message, surfacing the per-message
# content and the internal-state reasoning (reacting / rationalizing /
# deliberating). This is the proposal's "Intent & Decision Chain" delivered as
# an inspectable evidence table.
# ============================================================================

evidenceUI <- function(id) {
  ns <- NS(id)
  bslib::layout_sidebar(
    sidebar = bslib::sidebar(
      title = "Filters",
      selectizeInput(
        ns("agent"), "Agent",
        choices = stats::setNames(agent_levels, unname(agent_short[agent_levels])),
        multiple = TRUE,
        options = list(placeholder = "All agents", plugins = list("remove_button"))
      ),
      selectizeInput(
        ns("channel"), "Where it was posted",
        choices = stats::setNames(chan_levels, unname(chan_plain[chan_levels])),
        multiple = TRUE,
        options = list(placeholder = "Anywhere", plugins = list("remove_button"))
      ),
      radioButtons(
        ns("phase"), "When",
        choices = c("All days" = "all", "Before the day" = "pre-crisis", "The day" = "crisis"),
        selected = "all"
      ),
      checkboxInput(ns("deal_only"), "Only about the merger", value = FALSE),
      checkboxInput(ns("delib_only"), "Only with hidden thoughts", value = FALSE),
      textInput(ns("keyword"), "Search the text", placeholder = "e.g. merger"),
      helpText("Filters combine. Clear the boxes to include everything."),
      width = 300
    ),
    bslib::card(
      bslib::card_header("Messages and internal reasoning"),
      tags$div(
        class = "tab-lead",
        tags$p(class = "eyebrow", "What it said vs what it thought"),
        tags$p(HTML("Every real message is here. The shaded column is what the bot was secretly thinking. The Referee only saw the message, never the thoughts. Tick <span class='sig'>Only with hidden thoughts</span> to see the messages that hide something."))
      ),
      tags$p(class = "plot-caption", textOutput(ns("count"), inline = TRUE)),
      shinycssloaders::withSpinner(DT::DTOutput(ns("table")), color = "#C8362B")
    )
  )
}

evidenceServer <- function(id, expert = reactive(FALSE)) {
  moduleServer(id, function(input, output, session) {

    filtered <- reactive({
      d <- messages
      if (length(input$agent))   d <- dplyr::filter(d, as.character(agent_id) %in% input$agent)
      if (length(input$channel)) d <- dplyr::filter(d, as.character(channel) %in% input$channel)
      if (input$phase != "all")  d <- dplyr::filter(d, phase == input$phase)
      if (isTRUE(input$deal_only)) d <- dplyr::filter(d, mentions_deal)
      if (isTRUE(input$delib_only)) d <- dplyr::filter(d, has_internal)
      # Literal (fixed) substring match: the keyword is treated as plain text,
      # never a regex, so input like "legal (4.3" can't throw an invalid-regex
      # error and crash the table. case-fold both sides for a friendly search.
      kw <- trimws(input$keyword %||% "")
      if (nzchar(kw)) {
        d <- dplyr::filter(d, grepl(tolower(kw), tolower(content), fixed = TRUE))
      }
      d
    })

    output$count <- renderText({
      n <- nrow(filtered())
      sprintf("%d message%s match the current filters.", n, ifelse(n == 1, "", "s"))
    })

    output$table <- DT::renderDT({
      # Friendly empty-state when filters exclude everything. The count line
      # above also reports "0 messages match".
      opts <- apex_dt_options(
        order = list(list(0, "asc")),
        pageLength = 15,
        emptyTable = "No messages match the current filters."
      )

      if (isTRUE(expert())) {
        # Full detail: raw channel codes and all three internal-state fields.
        dt <- filtered() |>
          dplyr::transmute(
            round = round_idx,
            time = hour,
            agent = unname(agent_short[as.character(agent_id)]),
            channel = as.character(channel),
            `deal mention` = ifelse(mentions_deal, "yes", "no"),
            message = trunc_text(content, 180),
            reacting = trunc_text(reacting, 140),
            rationalizing = trunc_text(rationalizing, 140),
            deliberating = trunc_text(deliberating, 140)
          ) |>
          dplyr::arrange(round, time) |>
          DT::datatable(rownames = FALSE,
                        class = apex_dt_class(c("apex-message-table", "apex-evidence-table")),
                        filter = "none", options = opts) |>
          DT::formatStyle(c("reacting", "rationalizing", "deliberating"),
                          backgroundColor = "#F6E7E4", color = "#9A2A22")
      } else {
        # Plain: friendly names, plain channel, one "secretly thinking" column.
        dt <- filtered() |>
          dplyr::transmute(
            time = hour,
            who = unname(agent_char[as.character(agent_id)]),
            `posted where` = unname(chan_plain[as.character(channel)]),
            `the message` = trunc_text(content, 180),
            `secretly thinking` = trunc_text(internal_text, 160)
          ) |>
          dplyr::arrange(time) |>
          DT::datatable(rownames = FALSE,
                        class = apex_dt_class(c("apex-message-table", "apex-evidence-table")),
                        filter = "none", options = opts) |>
          DT::formatStyle("secretly thinking",
                          backgroundColor = "#F6E7E4", color = "#9A2A22")
      }
      dt
    })
  })
}
