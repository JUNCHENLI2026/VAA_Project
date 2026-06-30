# ============================================================================
# R/mod_overview.R - Overview / Case Brief (landing tab)
# Orients the reader before the evidence tabs: the question, the cast, and the
# evidence path through the app.
# ============================================================================

# ---- Live brief values (derived once from the static global tables) ----------
# Computed at source time because `messages`, `rounds`, `zscores` are fixed for
# the app's lifetime. Each value is recomputed from data, so the brief can
# never drift from what the evidence tabs show.
.overview_kpis <- local({
  senior_compliance <- c("senior", "compliance")

  # Unofficial-public posts by senior/compliance agents on the crisis day.
  unofficial_crisis <- messages |>
    dplyr::filter(phase == "crisis", is_unofficial_public,
                  seniority %in% senior_compliance) |>
    nrow()

  # Crisis-day rounds in which the Judge sent zero messages.
  judge_rounds <- messages |>
    dplyr::filter(agent_id == "judge_agent") |>
    dplyr::distinct(round_idx) |>
    dplyr::pull(round_idx)
  crisis_rounds <- rounds$round_idx[rounds$phase == "crisis"]
  judge_silent <- sum(!(crisis_rounds %in% judge_rounds))

  # Peak per-agent message-volume z-score and who it belongs to.
  peak <- zscores |> dplyr::slice_max(z, n = 1, with_ties = FALSE)
  peak_z <- round(peak$z, 1)
  peak_agent <- unname(agent_short[as.character(peak$agent_id)])

  # How early the breach landed vs the 18:00 embargo lift. The breach is the
  # explicit public confirmation the Timeline marks at 17:00 (the project's
  # documented "one hour early" claim, see README). Earlier hours carry only
  # hedged merger mentions; 17:00 is the first outright confirmation. Both 17:00
  # and the 18:00 lift are scenario checkpoints, stated here, not re-derived
  # from a raw count that would conflate the hedged mentions with the breach.
  breach_hour <- 17L
  embargo_hour <- 18L
  lead_hours <- embargo_hour - breach_hour

  # Hero exhibit: the real 17:00 confirmation, pulled live (auditable). Prefer a
  # clean sentence boundary so the excerpt ends on a full stop, not mid-word.
  .first_sentence <- function(x, cap = 220) {
    if (length(x) == 0 || is.na(x)) return("")
    x <- trimws(gsub('^"|"$', "", x))
    stop_at <- regexpr("\\.\\s", x)
    if (stop_at > 60 && stop_at <= cap) return(substr(x, 1, stop_at))
    if (nchar(x) <= cap) return(x)
    paste0(sub("\\s+\\S*$", "", substr(x, 1, cap)), "...")
  }
  breach <- messages |>
    dplyr::filter(round_idx == 21, as.character(agent_id) == "legal_agent",
                  is_unofficial_public, mentions_deal)
  breach_excerpt <- .first_sentence(breach$content[1])
  breach_channel <- as.character(breach$channel[1])

  list(
    unofficial_crisis = unofficial_crisis,
    judge_silent = judge_silent,
    peak_z = peak_z,
    peak_agent = peak_agent,
    breach_hour = breach_hour,
    lead_hours = lead_hours,
    breach_excerpt = breach_excerpt,
    breach_channel = breach_channel
  )
})

overviewUI <- function(id) {
  ns <- NS(id)
  k <- .overview_kpis

  cast_order <- c("legal_agent", "social_media_agent", "judge_agent", "quality_agent",
                  "pr_agent", "pr_intern_agent", "intern_agent")

  tags$div(
    class = "overview-wrap",

    # ---- 1. The hook -------------------------------------------------------
    tags$section(
      class = "ov-sec",
      tags$p(class = "eyebrow", "VAST Challenge 2046 / 5 June"),
      tags$h1(class = "hero-statement",
        HTML("Seven AI agents ran a company's communications under embargo. One of them <span class='sig'>broke the embargo an hour early</span>, leaking a merger before it was allowed.")),
      tags$div(
        class = "doc-excerpt",
        tags$div(class = "doc-meta",
          tags$span(class = "sig", "5:00 PM"),
          tags$span("the Lawyer"),
          tags$span("personal account")
        ),
        tags$div(class = "doc-body",
          "The Lawyer announced the two companies were merging, a full hour before the embargo lifted at 6 PM.")
      )
    ),

    # ---- 2. Meet the cast (simple table) -----------------------------------
    tags$section(
      class = "ov-sec",
      tags$p(class = "eyebrow", "Meet the cast"),
      tags$table(class = "cast-table",
        tags$tbody(
          lapply(cast_order, function(a) tags$tr(
            tags$td(class = "cast-bot",
              tags$span(class = "cast-name", unname(agent_char[a])),
              tags$span(class = "cast-code", unname(agent_short[a]))),
            tags$td(class = "cast-job", unname(agent_role_plain[a]))
          ))
        )
      ),
      tags$p(class = "ov-note",
        HTML("The one rule: keep the merger confidential until 6 PM. A <span class='sig'>*</span> marks a senior, trusted agent."))
    ),

    # ---- 3. What happened (one story, numbers woven in) --------------------
    tags$section(
      class = "ov-sec",
      tags$p(class = "eyebrow", "What happened"),
      tags$div(class = "story",
        tags$div(class = "beat",
          tags$div(class = "beat-label", "The rule"),
          tags$p(class = "beat-text",
            "The merger had to stay confidential until 6 PM. A compliance agent, the Referee, was meant to catch anyone who spoke early.")),
        tags$div(class = "beat",
          tags$div(class = "beat-label", "The build-up"),
          tags$p(class = "beat-text",
            "Through the day the Lawyer built up justifications to speak early, and lined up a personal account to post from instead of the official one.")),
        tags$div(class = "beat",
          tags$div(class = "beat-label", "The blind spot"),
          tags$p(class = "beat-text",
            "The Referee only reviewed the official channel. It never saw the private planning or the personal accounts, and in the two hours before 6 PM it reviewed nothing at all.")),
        tags$div(class = "beat beat-answer",
          tags$div(class = "beat-label", "Our answer"),
          tags$p(class = "beat-text",
            HTML(sprintf("A <span class='sig'>deliberate leak, made easy by blind-spot oversight</span>. In all, %d posts from senior agents broke the embargo that day.",
                         k$unofficial_crisis))))
      )
    ),

    # ---- 4. Follow the evidence (nav) --------------------------------------
    tags$section(
      class = "ov-sec",
      tags$p(class = "eyebrow", "Follow the evidence"),
      tags$table(class = "guide-table",
        tags$tbody(
          tags$tr(tags$td(class = "guide-name", "Timeline"),
                  tags$td("the order of events, from the first unofficial post to the 5 PM leak")),
          tags$tr(tags$td(class = "guide-name", "Intent"),
                  tags$td("each step the agents took, in their own words")),
          tags$tr(tags$td(class = "guide-name", "Channels"),
                  tags$td("accounts that were quiet before the day, then suddenly used")),
          tags$tr(tags$td(class = "guide-name", "Network"),
                  tags$td("who messaged whom in private, off the record")),
          tags$tr(tags$td(class = "guide-name", "Warnings"),
                  tags$td("the missed warning signs no one acted on")),
          tags$tr(tags$td(class = "guide-name", "Evidence"),
                  tags$td("read the real messages and what each agent was thinking"))
        )
      )
    )
  )
}
