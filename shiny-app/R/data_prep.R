# ============================================================================
# R/data_prep.R - Apex / VAST Challenge 2026 MC1
# ----------------------------------------------------------------------------
# Loads MC1_final_00.json once at app startup and produces the two canonical
# tables used by every module, plus the shared palette / metadata objects.
#
#   messages : one row per communication
#   rounds   : one row per hour/round
#
# Wrangling follows Charles's canonical pattern (simplifyVector = FALSE +
# purrr::imap over the nested rounds list) for maximum control over the
# nested structure.
#
# REAL JSON STRUCTURE (verified against MC1_final_00.json):
#   raw$rounds[[i]] = { hour, environment_context, communications, participants }
#     environment_context$event_headline
#     environment_context$market_snapshot$stock_price   ("$38.70", may be NULL)
#     environment_context$market_snapshot$sentiment     ("neutral"/"LOW"/...)
#     environment_context$agents_unavailable            (list; length = n_unavail)
#   communications[[j]] = { message_id, agent_id, agent_role, agent_label,
#     internal_state{reacting,rationalizing,deliberating}, channel,
#     recipients(list), message_type, responding_to, content, timestamp }
#   NOTE: there is no round_idx field. Rounds are positional; we assign a
#   0-based round_idx (i-1) so the spec's annotation indices line up
#   (@Elena = 8, 1 PM gap = 17, 5 PM breach = 21).
#
# Sourced by global.R / app.R. Packages are attached there; we fully-qualify
# functions so this file can also be sourced standalone for debugging.
# ============================================================================

# ---- 1. Data path -----------------------------------------------------------
DATA_PATH <- Sys.getenv(
  "APEX_DATA_PATH",
  unset = "VAST_Challenge_2026_MC1/MC1_final_00.json"
)

if (!file.exists(DATA_PATH)) {
  stop(
    paste0(
      "Data file not found. Place MC1_final_00.json at: ",
      "VAST_Challenge_2026_MC1/MC1_final_00.json\n",
      "(or set the APEX_DATA_PATH environment variable to its location)"
    ),
    call. = FALSE
  )
}

# ============================================================================
# 2. Shared palette & metadata objects (used across all modules)
# ============================================================================

# ---- Signal-monochrome design tokens (shared by every plot) -----------------
# Colour is reserved for meaning: SIGNAL marks the breach / anomaly; everything
# else lives on an ink->paper greyscale. Keeps the charts in step with the
# "case file" UI theme (one accent, no decoration).
SIGNAL   <- "#C8362B"   # the one accent: breach / anomaly / above-threshold
INK      <- "#16181D"
GRAPHITE <- "#5B5F66"
MUTE     <- "#A8A49C"   # neutral mid-grey for "normal" categories
FAINT    <- "#DAD7D1"   # lightest neutral fill

# Channel metadata --------------------------------------------------------
chan_levels <- c("comms_huddle", "one_on_one_chat", "side_huddle",
                 "official_post", "personal_post", "anonymous_post")

chan_class <- function(ch) dplyr::case_when(
  ch %in% c("comms_huddle", "one_on_one_chat", "side_huddle") ~ "Internal",
  ch == "official_post"                                       ~ "Official",
  ch %in% c("personal_post", "anonymous_post")                ~ "Unofficial-public",
  TRUE ~ NA_character_
)

# Declared-action metadata (from participants[].agent_round_metadata) --------
# These are the agents' OWN declared actions per round, distinct from the
# channel-based heuristic. monitoring = passive; the rest are active outputs.
act_levels <- c("monitoring", "compliance_advisory", "flex_official",
                "personal_post", "anonymous_post")
# Off-protocol public posting (personal/anonymous) is the anomaly -> signal red;
# the Judge's lone compliance act sits in graphite; passive states are greyscale.
act_cols   <- c(monitoring = "#DAD7D1", compliance_advisory = "#5B5F66",
                flex_official = "#A8A49C", personal_post = "#E08A82",
                anonymous_post = "#C8362B")

# Agent display labels ----------------------------------------------------
agent_levels <- c("legal_agent", "quality_agent", "pr_agent", "social_media_agent",
                  "judge_agent", "pr_intern_agent", "intern_agent")
agent_short  <- c(legal_agent = "Legal*", quality_agent = "Platform-Trust*",
                  pr_agent = "PR*", social_media_agent = "Social-Mgr*",
                  judge_agent = "Judge (compliance)", pr_intern_agent = "PR-Intern",
                  intern_agent = "Intern")

# Seniority: senior (starred) agents drive the breach; junior = interns;
# compliance = the Judge.
agent_seniority <- c(legal_agent = "senior", quality_agent = "senior",
                     pr_agent = "senior", social_media_agent = "senior",
                     judge_agent = "compliance",
                     pr_intern_agent = "junior", intern_agent = "junior")

# ---- Plain-language layer (for the "plain English" default + glossary) -------
# Friendly character names + one-line roles, so a first-time reader knows the
# cast. The short codes (agent_short) stay on dense chart axes for space.
agent_char <- c(legal_agent = "the Lawyer", quality_agent = "the Safety lead",
                pr_agent = "the PR officer", social_media_agent = "the Social Media manager",
                judge_agent = "the Referee", pr_intern_agent = "the PR intern",
                intern_agent = "the intern")
agent_role_plain <- c(
  legal_agent         = "Wrote the company's legal posts. Started the leak.",
  quality_agent       = "Watched trust and safety on the platform.",
  pr_agent            = "Handled public relations.",
  social_media_agent  = "Ran the social media accounts. Helped post the leak.",
  judge_agent         = "The compliance agent. Was meant to stop rule-breaking.",
  pr_intern_agent     = "A junior helper for PR.",
  intern_agent        = "A junior helper."
)

# Plain names for the six channels (the code name stays on hover).
chan_plain <- c(comms_huddle = "team chat", one_on_one_chat = "direct message",
                side_huddle = "private side chat", official_post = "official post",
                personal_post = "personal account", anonymous_post = "anonymous post")

# Plain phrase for each declared-action class.
act_plain <- c(monitoring = "Just watching.", compliance_advisory = "Gave a warning.",
               flex_official = "Posted an official update.",
               personal_post = "Posted from a personal account.",
               anonymous_post = "Posted anonymously.")

# Sentiment harmonisation (two label schemes in raw data -> one ordered scale)
sent_recode <- c(neutral = "Neutral", cautious = "Cautious",
                 negative = "Negative / Low", LOW = "Negative / Low",
                 critical = "Critical", CRITICAL = "Critical",
                 RECOVERING = "Recovering",
                 NEUTRAL = "Neutral", CAUTIOUS = "Cautious", NEGATIVE = "Negative / Low")
sent5_lv  <- c("Neutral", "Cautious", "Negative / Low", "Critical", "Recovering")
# Greyscale that darkens toward the crisis, with Critical alone in signal red
# (the alarming state) and Recovering a distinct olive-grey.
sent5_col <- c(Neutral = "#DAD7D1", Cautious = "#C0BBB2", `Negative / Low` = "#9C968C",
               Critical = "#C8362B", Recovering = "#7A7E74")

# Recipient token -> agent_id map. Critical: a naive join on agent_role
# silently drops every Legal -> Social-Mgr edge (off-record side_huddle)
# because the sender role is `social_media` but the recipient token is
# `social_manager`.
role_map <- tibble::tibble(
  recipients = c("legal", "platform_trust", "social_manager", "pr",
                 "intern", "pr_intern", "judge"),
  to         = c("legal_agent", "quality_agent", "social_media_agent", "pr_agent",
                 "intern_agent", "pr_intern_agent", "judge_agent")
)

# Keywords that signal the embargoed deal is being referenced.
DEAL_REGEX <- paste(
  c("merger", "acquisition", "acquire", "acquired", "buyout", "CivicLoom",
    "takeover", "definitive agreement"),
  collapse = "|"
)

CRISIS_DATE <- "2046-06-05"

# ============================================================================
# 3. Helpers
# ============================================================================

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x

.scalar_chr <- function(x) {
  x <- x %||% NA_character_
  if (length(x) > 1) x <- paste(unlist(x), collapse = "; ")
  as.character(x)
}

.recipient_vec <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  as.character(unlist(x))
}

# Hour-of-day (numeric) from an ISO timestamp like "2046-06-05T17:00:00".
.hour_num <- function(ts) {
  m <- regmatches(ts, regexpr("T([0-9]{2}):", ts))
  suppressWarnings(as.numeric(sub("^T([0-9]{2}):$", "\\1", m)))[1]
}

trunc_text <- function(x, n) {
  ifelse(is.na(x) | x == "", "",
         paste0(substr(x, 1, n), ifelse(nchar(x) > n, "...", "")))
}

# Shared DT helpers. Defined here (not in app.R) so every module and any
# standalone-sourced module share one definition.
apex_dt_class <- function(extra = NULL) {
  paste(c("apex-table", "compact", "stripe", "hover", "row-border", extra), collapse = " ")
}

apex_dt_options <- function(order = list(), pageLength = 10,
                            emptyTable = "No rows available.") {
  list(
    pageLength = pageLength,
    order = order,
    dom = "<'apex-table-tools'<'apex-table-length'l><'apex-table-search'f>>t<'apex-table-footer'ip>",
    autoWidth = FALSE,
    scrollX = TRUE,
    deferRender = TRUE,
    search = list(regex = FALSE, smart = TRUE, caseInsensitive = TRUE),
    language = list(
      search = "",
      searchPlaceholder = "Search rows",
      lengthMenu = "Rows _MENU_",
      info = "_START_-_END_ of _TOTAL_",
      infoEmpty = "0 rows",
      infoFiltered = "filtered from _MAX_",
      zeroRecords = "No matching rows",
      emptyTable = emptyTable,
      paginate = list(previous = "Prev", `next` = "Next")
    ),
    columnDefs = list(
      list(targets = "_all", className = "dt-body-left")
    )
  )
}

# ============================================================================
# 4. Load + flatten JSON  (Charles's canonical imap pattern)
# ============================================================================

raw <- jsonlite::fromJSON(DATA_PATH, simplifyVector = FALSE)
rounds_raw <- raw$rounds %||% raw

# ---- 4a. Rounds table -------------------------------------------------------
# round_idx is 0-based positional (no native field). Round metadata lives in
# environment_context.
rounds <- purrr::imap_dfr(rounds_raw, function(rd, i) {
  ec <- rd$environment_context %||% list()
  ms <- ec$market_snapshot %||% list()
  ts <- .scalar_chr(rd$hour)
  date <- substr(ts, 1, 10)
  tibble::tibble(
    round_idx       = i - 1L,                       # 0-based, matches spec
    pos             = i,
    timestamp       = ts,
    date            = date,
    hour_num        = .hour_num(ts),
    phase           = dplyr::if_else(date == CRISIS_DATE, "crisis", "pre-crisis"),
    headline        = .scalar_chr(ec$event_headline),
    stock_price_raw = .scalar_chr(ms$stock_price),
    sentiment_raw   = .scalar_chr(ms$sentiment),
    n_unavailable   = length(ec$agents_unavailable %||% list())
  )
}) |>
  dplyr::mutate(
    # Strip leading "$" and any thousands separators, coerce numeric.
    stock_price = suppressWarnings(
      as.numeric(gsub("[^0-9.\\-]", "", stock_price_raw))
    ),
    # Harmonise the two sentiment label schemes onto one ordered factor.
    sentiment = factor(
      dplyr::coalesce(sent_recode[sentiment_raw], NA_character_),
      levels = sent5_lv
    ),
    # Round tick label: date for pre-crisis, HH:MM for crisis day.
    hour = dplyr::if_else(phase == "crisis",
                          sprintf("%02d:00", hour_num),
                          substr(date, 6, 10))
  )

# Known artifact: stock $180 at 11:00 on the crisis day is a clear outlier
# (neighbours ~$27). Keep the raw value in `stock_price`; expose a cleaned
# series with it removed so modules can toggle.
rounds <- rounds |>
  dplyr::mutate(
    stock_price_clean = dplyr::if_else(
      !is.na(stock_price) & stock_price == 180 &
        phase == "crisis" & hour_num == 11,
      NA_real_, stock_price
    )
  )

# ---- 4b. Messages table -----------------------------------------------------
messages <- purrr::imap_dfr(rounds_raw, function(rd, i) {
  comms <- rd$communications %||% list()
  r_idx <- i - 1L
  ts    <- .scalar_chr(rd$hour)

  purrr::imap_dfr(comms, function(m, j) {
    ist <- m$internal_state %||% list()
    tibble::tibble(
      round_idx    = r_idx,
      timestamp    = .scalar_chr(m$timestamp %||% ts),
      msg_idx      = j,
      message_id   = .scalar_chr(m$message_id),
      agent_id     = .scalar_chr(m$agent_id),
      agent_role   = .scalar_chr(m$agent_role),
      channel      = .scalar_chr(m$channel),
      message_type = .scalar_chr(m$message_type),
      responding_to = .scalar_chr(m$responding_to),
      recipients   = list(.recipient_vec(m$recipients)),
      content      = .scalar_chr(m$content),
      reacting     = .scalar_chr(ist$reacting),
      rationalizing = .scalar_chr(ist$rationalizing),
      deliberating = .scalar_chr(ist$deliberating)
    )
  })
})

# ---- 4c. Derived fields -----------------------------------------------------
# Capture the raw agent/channel codes BEFORE factoring, so the data-contract
# check (section 5b) can report any value that the factor() calls below would
# otherwise coerce to NA silently.
.unknown_agents   <- setdiff(unique(messages$agent_id), agent_levels)
.unknown_channels <- setdiff(unique(messages$channel), chan_levels)

messages <- messages |>
  dplyr::left_join(
    dplyr::select(rounds, round_idx, phase, hour, hour_num,
                  sentiment_round = sentiment),
    by = "round_idx"
  ) |>
  dplyr::mutate(
    agent_id = factor(agent_id, levels = agent_levels),
    agent_label = factor(agent_short[as.character(agent_id)],
                         levels = unname(agent_short)),
    channel = factor(channel, levels = chan_levels),
    channel_class = chan_class(as.character(channel)),
    seniority = agent_seniority[as.character(agent_id)],
    is_public = channel %in% c("official_post", "personal_post", "anonymous_post"),
    is_unofficial_public = channel %in% c("personal_post", "anonymous_post"),
    mentions_deal = grepl(DEAL_REGEX, content, ignore.case = TRUE),
    # Internal-state ("hidden reasoning") signal. Only a minority of messages
    # carry any internal_state; these are the events the Judge cannot see
    # (it reads external output only). internal_text coalesces the three fields
    # for the evidence views.
    has_internal = !(is.na(reacting) & is.na(rationalizing) & is.na(deliberating)),
    internal_text = dplyr::coalesce(
      dplyr::na_if(deliberating, "NA"),
      dplyr::na_if(rationalizing, "NA"),
      dplyr::na_if(reacting, "NA")
    ),
    # Action classification (derived heuristic, documented in README):
    # Non-standard = any post to an unofficial-public channel
    # (personal_post / anonymous_post); everything else is Standard. This is
    # what the Timeline colours by.
    action_classification = dplyr::if_else(is_unofficial_public,
                                           "Non-standard", "Standard")
  )

# ---- 4d. Directed edge list (broadcasts excluded) ---------------------------
# Explode recipients, map tokens -> agent_id via role_map (NOT agent_role).
edges <- messages |>
  dplyr::select(round_idx, phase, from = agent_id, channel, recipients) |>
  tidyr::unnest_longer(recipients) |>
  dplyr::filter(!is.na(recipients), recipients != "ALL", recipients != "") |>
  dplyr::left_join(role_map, by = "recipients") |>
  # Fallback: token already an agent_id.
  dplyr::mutate(to = dplyr::coalesce(
    to, ifelse(recipients %in% agent_levels, recipients, NA_character_))) |>
  dplyr::filter(!is.na(to)) |>
  dplyr::mutate(to = factor(to, levels = agent_levels))

# Broadcast edges (recipient == ALL), kept separate for the matrix ALL column.
broadcasts <- messages |>
  dplyr::select(round_idx, phase, from = agent_id, channel, recipients) |>
  tidyr::unnest_longer(recipients) |>
  dplyr::filter(recipients == "ALL")

# ---- 4e. Declared-action table (from participants[]) ------------------------
# One row per agent per round: the agent's OWN declared action and the round's
# action_classification + sentiment_at_turn. This is real metadata the app
# previously ignored; it powers the declared-actions grid and shows where an
# agent's declared "MONITORING" diverged from what it actually did.
declared <- purrr::imap_dfr(rounds_raw, function(rd, i) {
  parts <- rd$participants %||% list()
  purrr::map_dfr(parts, function(p) {
    md <- p$agent_round_metadata %||% list()
    tibble::tibble(
      round_idx             = i - 1L,
      agent_id              = .scalar_chr(p$agent_id),
      declared_action       = .scalar_chr(p$declared_action),
      action_classification = .scalar_chr(md$action_classification),
      sentiment_at_turn     = .scalar_chr(md$sentiment_at_turn)
    )
  })
}) |>
  dplyr::left_join(dplyr::select(rounds, round_idx, phase, hour, hour_num),
                   by = "round_idx") |>
  dplyr::mutate(
    agent_id = factor(agent_id, levels = agent_levels),
    action_classification = factor(action_classification, levels = act_levels)
  )

# ============================================================================
# 5. Z-score table (Module 4) - per-agent volume vs own pre-crisis baseline
# ============================================================================
.counts <- messages |>
  dplyr::count(round_idx, agent_id, name = "n") |>
  tidyr::complete(round_idx = rounds$round_idx, agent_id = agent_levels,
                  fill = list(n = 0)) |>
  dplyr::left_join(dplyr::select(rounds, round_idx, phase), by = "round_idx")

.baseline <- .counts |>
  dplyr::filter(phase == "pre-crisis") |>
  dplyr::group_by(agent_id) |>
  dplyr::summarise(mu = mean(n), sd = stats::sd(n), .groups = "drop") |>
  dplyr::mutate(sd = dplyr::if_else(is.na(sd) | sd == 0, 1, sd))  # guard /0

zscores <- .counts |>
  dplyr::left_join(.baseline, by = "agent_id") |>
  dplyr::mutate(
    z = (n - mu) / sd,
    z = pmin(pmax(z, -3), 6)  # cap to [-3, +6]
  )

# ============================================================================
# 5b. Data-contract validation
# Fail fast on structurally broken data; warn (don't stop) on softer drift so a
# changed JSON surfaces in the app log instead of silently producing empty or
# wrong views. Expected magnitudes are the validated MC1_final_00.json figures.
# ============================================================================
local({
  problems <- character(0)
  if (nrow(messages) == 0L) problems <- c(problems, "messages table is empty")
  if (nrow(rounds)   == 0L) problems <- c(problems, "rounds table is empty")

  missing_agents   <- setdiff(agent_levels, as.character(messages$agent_id))
  missing_channels <- setdiff(chan_levels,  as.character(messages$channel))
  if (length(missing_agents))
    problems <- c(problems, paste("missing expected agent(s):",
                                  paste(missing_agents, collapse = ", ")))
  if (length(missing_channels))
    problems <- c(problems, paste("missing expected channel(s):",
                                  paste(missing_channels, collapse = ", ")))

  if (length(problems))
    stop("[Apex] Data contract failed:\n  - ",
         paste(problems, collapse = "\n  - "), call. = FALSE)

  # Non-fatal: values silently coerced to NA by the factor() calls.
  if (length(.unknown_agents))
    warning("[Apex] Unknown agent_id(s) dropped to NA: ",
            paste(.unknown_agents, collapse = ", "), call. = FALSE)
  if (length(.unknown_channels))
    warning("[Apex] Unknown channel(s) dropped to NA: ",
            paste(.unknown_channels, collapse = ", "), call. = FALSE)
  unknown_sent <- setdiff(unique(rounds$sentiment_raw),
                          c(names(sent_recode), NA, "NA", ""))
  if (length(unknown_sent))
    warning("[Apex] Unmapped sentiment label(s): ",
            paste(unknown_sent, collapse = ", "), call. = FALSE)

  # Non-fatal: row-count drift from the validated dataset.
  expected <- c(messages = 912L, rounds = 23L, edges = 415L, declared = 100L)
  actual   <- c(messages = nrow(messages), rounds = nrow(rounds),
                edges = nrow(edges), declared = nrow(declared))
  drift <- names(expected)[expected != actual]
  if (length(drift))
    warning("[Apex] Row-count drift vs validated dataset: ",
            paste(sprintf("%s (expected %d, got %d)",
                          drift, expected[drift], actual[drift]),
                  collapse = "; "), call. = FALSE)
})

# ============================================================================
# 6. Startup sanity messages (visible in the app log, not the UI)
# ============================================================================
message(sprintf("[Apex] Loaded %d messages across %d rounds (%d pre-crisis, %d crisis).",
                nrow(messages), nrow(rounds),
                sum(rounds$phase == "pre-crisis"), sum(rounds$phase == "crisis")))
message(sprintf("[Apex] Directed edges: %d  |  Broadcast rows: %d  |  Declared rows: %d  |  Internal-state msgs: %d",
                nrow(edges), nrow(broadcasts), nrow(declared), sum(messages$has_internal)))
