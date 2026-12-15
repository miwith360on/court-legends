# ============================================================
# Court Legends  -  Player Stats screen
#
# Drop this file next to app.R, then add three lines to app.R:
#   1. Near the top, after library(shiny):    source("stats.R")
#   2. In the UI, where the menu buttons are:   stats_button()
#      (for example next to "Quick battle" on the hub screen)
#   3. Inside server <- function(input, output, session) { ... },
#      after rv <- reactiveValues(...):         stats_server(input, output, function() rv$player)
#
# Tapping "Player Stats" opens a phone-friendly stats screen for your
# active creature: level and XP, record, coins, the four attributes
# (with how much each has grown since you started), badges, trainers
# beaten, gear, your squad, and your rivals if your save has them.
# It only reads your save. It never changes it.
# ============================================================

`%||%` <- function(a, b) if (is.null(a)) b else a

# Where to look up the game's own objects (species, SHOP, TRAINERS...).
# stats_server() points this at the game's server, so the lookups work
# however app.R was loaded (RStudio, shinyapps.io, or source()).
.st_env <- new.env()
st_get <- function(name, mode = "any", ifnotfound = NULL) {
  get0(name, envir = .st_env$where %||% environment(st_get), mode = mode, ifnotfound = ifnotfound)
}

# ---- Small helpers --------------------------------------------------------
# Each one uses the game's own function when this copy of the game has it,
# and a safe fallback when it doesn't, so a renamed helper never breaks the screen.

st_num <- function(x, default = 0) {
  if (is.null(x) || !length(x) || !is.numeric(x) || is.na(x[1])) default else x[1]
}

st_xp_needed <- function(level) {
  f <- st_get("xp_needed", mode = "function")
  if (is.null(f)) round(50 * level^1.5) else f(level)
}

st_train_need <- function(stat) {
  f <- st_get("train_need", mode = "function")
  if (is.null(f)) ceiling(10 * (stat / 50)^2) else f(stat)
}

st_ovr <- function(cr) {
  f <- st_get("ovr", mode = "function")
  if (is.null(f)) round(mean(c(st_num(cr$shooting), st_num(cr$speed), st_num(cr$defense))))
  else f(cr)
}

# Starting stats for a creature's species (NULL if unknown)
st_base <- function(name) {
  sp <- st_get("species")
  if (is.list(sp) && !is.null(name) && name %in% names(sp)) sp[[name]] else NULL
}

# What the coach's gear and badges add to the active creature
st_bonus <- function(p) {
  f <- st_get("coach_bonus", mode = "function")
  out <- tryCatch(if (is.null(f)) NULL else f(p), error = function(e) NULL)
  out %||% list(shooting = 0, speed = 0, defense = 0, max_stamina = 0)
}

st_gear_names <- function(p) {
  shop <- st_get("SHOP")
  g <- p$gear %||% character(0)
  if (!length(g)) return(character(0))
  vapply(g, function(x) {
    if (is.list(shop) && !is.null(shop[[x]]$name)) shop[[x]]$name else as.character(x)
  }, character(1), USE.NAMES = FALSE)
}

st_all_badges <- function() {
  tr <- st_get("TRAINERS")
  if (!is.list(tr)) return(character(0))
  unique(unlist(lapply(tr, function(t) t$badge)))
}

st_trainer_total <- function() {
  tr <- st_get("TRAINERS")
  if (is.list(tr)) length(tr) else NA
}

st_bar <- function(frac, color, height = 10, marker = NULL) {
  pct <- round(100 * max(0, min(1, frac)))
  div(class = "cls-bar", style = sprintf("height:%dpx;", height),
      div(class = "cls-fill", style = sprintf("width:%d%%; background:%s;", pct, color)),
      if (!is.null(marker))
        div(class = "cls-mark", style = sprintf("left:%d%%;", round(100 * max(0, min(1, marker))))))
}

st_chips <- function(items, empty) {
  if (!length(items)) return(div(class = "cls-muted", empty))
  div(class = "cls-chips", lapply(items, function(x) span(class = "cls-chip", x)))
}

# ---- Sections -------------------------------------------------------------

st_header <- function(p) {
  lvl  <- st_num(p$level, 1)
  need <- st_xp_needed(lvl)
  xp   <- st_num(p$xp)
  w <- st_num(p$wins); l <- st_num(p$losses); g <- w + l
  winpct <- if (g > 0) sprintf("%d%%", round(100 * w / g)) else "No games"
  div(class = "cls-card cls-head",
      div(class = "cls-kicker", "Player stats"),
      div(class = "cls-name", p$name %||% "Your creature"),
      div(class = "cls-tiles",
          div(class = "cls-tile", div(class = "cls-big", lvl),  div(class = "cls-lab", "Level")),
          div(class = "cls-tile", div(class = "cls-big", st_ovr(p)), div(class = "cls-lab", "OVR")),
          div(class = "cls-tile", div(class = "cls-big", sprintf("%d-%d", w, l)),
              div(class = "cls-lab", sprintf("Record (%s)", winpct))),
          div(class = "cls-tile", div(class = "cls-big cls-gold", st_num(p$coins)),
              div(class = "cls-lab", "Coins"))),
      div(class = "cls-row", span("XP to level ", lvl + 1), strong(sprintf("%d / %d", xp, need))),
      st_bar(xp / need, "#ffd166", height = 12))
}

ST_ATTRS <- list(
  list(key = "shooting",    label = "Shooting",    base = "shooting", train = "shooting", color = "#f28c28"),
  list(key = "speed",       label = "Speed",       base = "speed",    train = "speed",    color = "#4dabf7"),
  list(key = "defense",     label = "Defense",     base = "defense",  train = "defense",  color = "#7f77dd"),
  list(key = "max_stamina", label = "Max stamina", base = "stamina",  train = "stamina",  color = "#3fb950")
)

st_attributes <- function(p) {
  base  <- st_base(p$name)
  bonus <- st_bonus(p)
  vals  <- vapply(ST_ATTRS, function(a) st_num(p[[a$key]]), numeric(1))
  # One shared scale, so the bars compare fairly with each other
  top   <- max(100, ceiling(max(vals) / 10) * 10 + 10)
  rows <- lapply(seq_along(ST_ATTRS), function(i) {
    a   <- ST_ATTRS[[i]]
    v   <- vals[i]
    b0  <- if (!is.null(base)) st_num(base[[a$base]], NA) else NA
    grow <- if (!is.na(b0)) v - b0 else NA
    gear <- st_num(bonus[[a$key]])
    # Stamina practice is measured against half of max stamina, like the game does
    need <- st_train_need(if (a$key == "max_stamina") v / 2 else v)
    prac <- st_num(p$train[[a$train]])
    sub <- c(
      if (!is.na(grow)) sprintf("%+d since you started", round(grow)),
      if (gear != 0) sprintf("%+d from gear and badges", round(gear)),
      sprintf("practice %d / %d to next +%d", round(prac), need, if (a$key == "max_stamina") 2 else 1))
    div(class = "cls-attr",
        div(class = "cls-row", span(a$label), strong(round(v))),
        st_bar(v / top, a$color, marker = if (!is.na(b0)) b0 / top),
        div(class = "cls-sub", paste(sub, collapse = "  |  ")))
  })
  div(class = "cls-card",
      div(class = "cls-kicker", "Attributes"),
      rows,
      if (!is.null(base)) div(class = "cls-note", "The white tick marks where each stat started."))
}

st_progress <- function(p) {
  all_b  <- st_all_badges()
  have_b <- p$badges %||% character(0)
  badge_items <- if (length(all_b)) {
    lapply(all_b, function(b)
      span(class = paste("cls-chip", if (b %in% have_b) "cls-on" else "cls-off"), b))
  } else NULL
  n_beat <- length(unique(p$beaten %||% character(0)))
  n_tr   <- st_trainer_total()

  sig <- st_get("sig_moves")[[p$name %||% ""]]
  sig_lvl <- st_get("SIG_LEVEL", ifnotfound = NA)
  sig_line <- if (!is.null(sig)) {
    unlocked <- is.na(sig_lvl) || st_num(p$level, 1) >= sig_lvl
    div(class = "cls-sig",
        strong(sig$name), span(" | ", sig$desc %||% ""),
        if (unlocked) span(class = "cls-ok", " (unlocked)")
        else span(class = "cls-muted", sprintf(" (unlocks at Lv %d)", sig_lvl)))
  }

  div(class = "cls-card",
      div(class = "cls-kicker", "Progress"),
      div(class = "cls-row",
          span("Badges"),
          strong(if (length(all_b)) sprintf("%d / %d", sum(all_b %in% have_b), length(all_b))
                 else length(have_b))),
      if (!is.null(badge_items)) div(class = "cls-chips", badge_items)
      else st_chips(have_b, "No badges yet"),
      div(class = "cls-row",
          span("Trainers beaten"),
          strong(if (is.na(n_tr)) n_beat else sprintf("%d / %d", n_beat, n_tr))),
      if (!is.na(n_tr) && n_tr > 0) st_bar(n_beat / n_tr, "#ff9f43", height = 8),
      div(class = "cls-row", span("Gear"), strong(length(p$gear %||% character(0)))),
      st_chips(st_gear_names(p), "No gear yet. The gear shop sells it."),
      div(class = "cls-row", span("Gatorades"), strong(st_num(p$drinks))),
      sig_line)
}

st_squad <- function(p) {
  bench <- p$bench %||% list()
  bench <- Filter(function(cr) is.list(cr) && !is.null(cr$name), bench)
  sq_max <- st_get("SQUAD_MAX", ifnotfound = NA)
  title <- if (is.na(sq_max)) sprintf("Squad (%d)", length(bench) + 1)
           else sprintf("Squad (%d / %d)", length(bench) + 1, sq_max)
  row <- function(cr, active = FALSE) {
    div(class = paste("cls-mate", if (active) "cls-active"),
        div(class = "cls-row",
            span(strong(cr$name), if (active) span(class = "cls-tag", "Active")),
            span(sprintf("Lv %d | OVR %d", st_num(cr$level, 1), st_ovr(cr)))),
        div(class = "cls-sub", sprintf("SHT %d  |  SPD %d  |  DEF %d  |  STA %d",
                                       round(st_num(cr$shooting)), round(st_num(cr$speed)),
                                       round(st_num(cr$defense)), round(st_num(cr$max_stamina)))))
  }
  div(class = "cls-card",
      div(class = "cls-kicker", title),
      row(p, active = TRUE),
      lapply(bench, row),
      if (!length(bench)) div(class = "cls-muted", "Beat a wild creature and ask it to join to grow your squad."))
}

# Rivals: only shown when the save has them. Reads common field names and
# shows whichever ones are there, so it works with different rival setups.
st_rivals <- function(p) {
  rv <- p$rivals %||% p$rival %||% p$nemesis
  if (is.null(rv) || !length(rv)) return(NULL)
  if (is.data.frame(rv)) rv <- lapply(seq_len(nrow(rv)), function(i) as.list(rv[i, , drop = FALSE]))
  else if (is.list(rv) && !is.null(rv$name)) rv <- list(rv)   # a single rival
  if (!is.list(rv)) return(NULL)
  nm <- names(rv)
  rows <- lapply(seq_along(rv), function(i) {
    r <- rv[[i]]
    if (!is.list(r)) return(NULL)
    name <- as.character(r$name %||% (if (!is.null(nm) && nzchar(nm[i])) nm[i] else sprintf("Rival %d", i)))[1]
    rw <- r$wins_vs_you %||% r$their_wins %||% r$wins
    rl <- r$losses_vs_you %||% r$their_losses %||% r$losses
    you_w <- r$your_wins %||% r$you_won %||% rl
    you_l <- r$your_losses %||% r$you_lost %||% rw
    facts <- c(
      if (!is.null(r$level)) sprintf("Lv %d", round(st_num(r$level, 1))),
      if (!is.null(r$creature) || !is.null(r$kind)) as.character(r$creature %||% r$kind)[1],
      if (!is.null(you_w) && !is.null(you_l))
        sprintf("You're %d-%d vs them", round(st_num(you_w)), round(st_num(you_l))),
      if (!is.null(r$mood) || !is.null(r$status) || !is.null(r$attitude))
        as.character(r$mood %||% r$status %||% r$attitude)[1],
      if (!is.null(r$last_score)) paste("Last game", as.character(r$last_score)[1]))
    div(class = "cls-mate",
        div(class = "cls-row", strong(name)),
        if (length(facts)) div(class = "cls-sub", paste(facts, collapse = "  |  ")))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(NULL)
  div(class = "cls-card",
      div(class = "cls-kicker", sprintf("Rivals (%d)", length(rows))),
      rows)
}

stats_panel <- function(p) {
  if (is.null(p)) {
    return(div(class = "cls-card",
               div(class = "cls-kicker", "Player stats"),
               div(class = "cls-muted", "Pick your first creature in the coach lab to see your stats.")))
  }
  tagList(st_header(p), st_attributes(p), st_progress(p), st_squad(p), st_rivals(p))
}

# ---- Look -----------------------------------------------------------------
stats_css <- "
.modal-content:has(#cl_stats) { background: #14161c; color: #e8e8e8; border: 2px solid #f28c28; border-radius: 12px; }
.modal-content:has(#cl_stats) .modal-body { padding: 12px; }
.modal-content:has(#cl_stats) .modal-footer { border-top: 1px solid #2d333d; }
@media (max-width: 600px) { .modal-dialog:has(#cl_stats) { margin: 8px auto; width: auto; } }
#cl_stats { font-family: 'Segoe UI', sans-serif; max-width: 560px; margin: 0 auto; }
#cl_stats .cls-card { background: #1f232b; border: 1px solid #2d333d; border-radius: 12px;
                      padding: 12px 14px; margin-bottom: 12px; }
#cl_stats .cls-head { border: 2px solid #f28c28; }
#cl_stats .cls-kicker { color: #f28c28; font-weight: 700; text-transform: uppercase; font-size: 12px; letter-spacing: .04em; }
#cl_stats .cls-name { font-size: 24px; font-weight: 800; margin: 2px 0 10px 0; }
#cl_stats .cls-tiles { display: grid; grid-template-columns: repeat(4, 1fr); gap: 8px; margin-bottom: 10px; }
@media (max-width: 480px) { #cl_stats .cls-tiles { grid-template-columns: repeat(2, 1fr); } }
#cl_stats .cls-tile { background: #14161c; border-radius: 10px; padding: 8px 6px; text-align: center; }
#cl_stats .cls-big { font-size: 22px; font-weight: 800; line-height: 1.1; }
#cl_stats .cls-gold { color: #ffd166; }
#cl_stats .cls-lab { color: #9aa4b2; font-size: 11px; margin-top: 2px; }
#cl_stats .cls-row { display: flex; justify-content: space-between; align-items: baseline; gap: 8px;
                     font-size: 15px; margin-top: 8px; }
#cl_stats .cls-bar { position: relative; background: #2d333d; border-radius: 6px; overflow: hidden; margin-top: 4px; }
#cl_stats .cls-fill { height: 100%; }
#cl_stats .cls-mark { position: absolute; top: 0; bottom: 0; width: 2px; background: #ffffff; opacity: .85; }
#cl_stats .cls-sub { color: #9aa4b2; font-size: 12px; margin-top: 3px; }
#cl_stats .cls-note { color: #9aa4b2; font-size: 11px; margin-top: 10px; }
#cl_stats .cls-attr { margin-bottom: 6px; }
#cl_stats .cls-chips { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 6px; }
#cl_stats .cls-chip { background: #2d333d; border-radius: 999px; padding: 3px 10px; font-size: 12px; }
#cl_stats .cls-on { background: #ff9f43; color: #14161c; font-weight: 700; }
#cl_stats .cls-off { color: #6b7280; }
#cl_stats .cls-muted { color: #9aa4b2; font-size: 13px; margin-top: 6px; }
#cl_stats .cls-sig { margin-top: 10px; font-size: 13px; color: #ffd166; }
#cl_stats .cls-ok { color: #3fb950; }
#cl_stats .cls-mate { border-top: 1px solid #2d333d; padding: 6px 0 8px 0; }
#cl_stats .cls-kicker + .cls-mate { border-top: none; }
#cl_stats .cls-row > span:last-child { white-space: nowrap; }
#cl_stats .cls-active strong { color: #f28c28; }
#cl_stats .cls-tag { background: #f28c28; color: #14161c; border-radius: 6px; font-size: 10px;
                     font-weight: 800; padding: 1px 6px; margin-left: 6px; text-transform: uppercase; }
"

# ---- Button and server ----------------------------------------------------
stats_button <- function(label = "Player Stats", class = NULL) {
  tagList(
    singleton(tags$head(tags$style(HTML(stats_css)))),
    actionButton("cl_stats_open", label, class = class))
}

# get_player: a function that returns the player save, e.g. function() rv$player
stats_server <- function(input, output, get_player) {
  .st_env$where <- parent.frame()
  output$cl_stats_body <- renderUI(stats_panel(get_player()))
  observeEvent(input$cl_stats_open, {
    showModal(modalDialog(
      div(id = "cl_stats", uiOutput("cl_stats_body")),
      title = NULL, easyClose = TRUE, size = "m",
      footer = modalButton("Close")))
  })
}
