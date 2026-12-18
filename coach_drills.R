# ============================================================
# Court Legends  -  Coach lab drills (its own module)
#
# Professor Hoops runs drills in the coach lab. Each drill is one practice
# session for one creature on your squad (active or bench):
#   Offense: Shooting drill, Ball-handling drill
#   Defense: Block drill, Steal drill
#   Other:   Conditioning
#   Weight room: Strength drill, Bulk up, Slim down (added by weight_room.R)
#
# A drill adds practice, the same practice that moves in games add, and turns
# into stat points with the same rule (train_need), plus a little XP. You earn
# one drill for every game you finish (win or lose) and can bank up to 3, so
# growth stays gradual and still comes from playing.
#
# Sessions are counted on each creature:
#   cd_off, cd_def            since its last stat reset (a reset needs one of each,
#                             see character_creation.R)
#   cd_off_total, cd_def_total  all time. Defense specialists
#                             (defense_specialists.R) read cd_def_total: every
#                             3 defensive sessions earns one.
#
# app.R sources this file inside tryCatch, so if it breaks, the rest of the
# game still runs (the coach lab just doesn't offer drills).
# The AI never uses drills.
# ============================================================

CD_DRILLS <- list(
  shooting = list(label = "Shooting drill",      side = "offense",
                  practice = list(shooting = 10),
                  desc = "Catch-and-shoot reps. Shooting practice."),
  handle   = list(label = "Ball-handling drill", side = "offense",
                  practice = list(speed = 10),
                  desc = "Cones and crossovers. Speed practice."),
  block    = list(label = "Block drill",         side = "defense",
                  practice = list(defense = 10),
                  desc = "Contest and swat at the rim. Defense practice."),
  steal    = list(label = "Steal drill",         side = "defense",
                  practice = list(speed = 5, defense = 5),
                  desc = "Jump passing lanes and poke the ball loose. Speed and defense practice."),
  condition = list(label = "Conditioning",       side = "other",
                   practice = list(stamina = 10),
                   desc = "Suicides on the baseline. Stamina practice.")
)
# Headings in the drill list. weight_room.R adds a "Weight room" section.
CD_SIDES <- c(offense = "Offense", defense = "Defense", other = "Conditioning")
CD_BANK <- 3      # drills you can save up
CD_XP   <- 10     # a game gives 15 to 60+, so a drill is a small nudge

cd_games <- function(p) (p$wins %||% 0) + (p$losses %||% 0)

# Drills ready to use. cd_seen (a coach field in app.R) marks the games already
# turned into drills. Older saves start with one drill ready.
cd_ready <- function(p) {
  if (is.null(p)) return(0)
  g <- cd_games(p)
  seen <- p$cd_seen %||% (g - 1)
  max(0, min(CD_BANK, g - seen))
}

# slot 0 = the active creature, 1.. = bench
cd_valid_slot <- function(p, i) {
  i <- suppressWarnings(as.integer(i))
  !is.null(p) && length(i) == 1 && !is.na(i) && i >= 0 && i <= length(p$bench %||% list())
}
cd_get <- function(p, i) if (identical(as.integer(i), 0L)) p else p$bench[[as.integer(i)]]
cd_set <- function(p, i, cr) {
  if (identical(as.integer(i), 0L)) { for (f in COACH_FIELDS) cr[[f]] <- p[[f]]; return(cr) }
  p$bench[[as.integer(i)]] <- cr
  p
}

# Practice into stat points (same rule as games), then XP and level-ups (same rule as games)
cd_apply <- function(cr, practice) {
  lines <- character(0)
  cr$train <- cr$train %||% list(shooting = 0, speed = 0, defense = 0, stamina = 0)
  for (k in intersect(names(practice), c("shooting", "speed", "defense", "stamina")))
    cr$train[[k]] <- (cr$train[[k]] %||% 0) + practice[[k]]
  for (s in c("shooting", "speed", "defense")) {
    while (cr$train[[s]] >= train_need(cr[[s]])) {
      cr$train[[s]] <- cr$train[[s]] - train_need(cr[[s]])
      cr[[s]] <- cr[[s]] + 1
      lines <- c(lines, sprintf("Practice paid off: %s +1 (now %d)", s, cr[[s]]))
    }
  }
  while (cr$train$stamina >= train_need(cr$max_stamina / 2)) {
    cr$train$stamina <- cr$train$stamina - train_need(cr$max_stamina / 2)
    cr$max_stamina <- cr$max_stamina + 2
    lines <- c(lines, sprintf("Conditioning paid off: max stamina +2 (now %d)", cr$max_stamina))
  }
  # weight_room.R: strength practice and weight changes
  if (exists("wr_drill_apply", mode = "function")) {
    w <- tryCatch(wr_drill_apply(cr, practice), error = function(e) NULL)
    if (!is.null(w)) { cr <- w$cr; lines <- c(lines, w$lines) }
  }
  cr$xp <- (cr$xp %||% 0) + CD_XP
  lines <- c(lines, sprintf("+%d XP", CD_XP))
  while (cr$xp >= xp_needed(cr$level)) {
    cr$xp <- cr$xp - xp_needed(cr$level)
    cr$level <- cr$level + 1
    cr$shooting <- cr$shooting + 1; cr$speed <- cr$speed + 1; cr$defense <- cr$defense + 1
    cr$max_stamina <- cr$max_stamina + 3
    lines <- c(lines, sprintf("LEVEL UP! %s is now level %d. All stats +1, max stamina +3", cr$name, cr$level))
  }
  list(cr = cr, lines = lines)
}

# Run one drill. Returns the updated coach and the lines to show.
cd_run <- function(p, i, drill) {
  d <- CD_DRILLS[[as.character(drill %||% "")]]
  if (!cd_valid_slot(p, i) || is.null(d)) return(list(player = p, lines = "That drill isn't available."))
  ready <- cd_ready(p)
  if (ready < 1) return(list(player = p, lines = "No drills ready. Finish a game to earn one."))
  cr <- cd_get(p, i)
  cr0 <- cr
  could_reset <- exists("cc_reset_ready", mode = "function") && isTRUE(cc_reset_ready(cr))
  if (d$side == "offense") { cr$cd_off <- (cr$cd_off %||% 0) + 1; cr$cd_off_total <- (cr$cd_off_total %||% 0) + 1 }
  if (d$side == "defense") { cr$cd_def <- (cr$cd_def %||% 0) + 1; cr$cd_def_total <- (cr$cd_def_total %||% 0) + 1 }
  a <- cd_apply(cr, d$practice); cr <- a$cr
  lines <- c(sprintf("%s finished the %s.", cr$name, tolower(d$label)), a$lines)
  if (!could_reset && exists("cc_reset_ready", mode = "function") && isTRUE(cc_reset_ready(cr)))
    lines <- c(lines, sprintf("Professor Hoops: Good work. %s has earned a stat reset. You'll find it right here.", cr$name))
  # defense_specialists.R: every 3 defense drills earns a specialty
  if (exists("ds_unlock_line", mode = "function"))
    lines <- c(lines, tryCatch(ds_unlock_line(cr0, cr), error = function(e) character(0)))
  p <- cd_set(p, i, cr)
  p$cd_seen <- cd_games(p) - (ready - 1)
  list(player = p, lines = lines)
}

# ---- UI ------------------------------------------------------------
cd_css <- "
.cd .cd-row { display: flex; align-items: center; justify-content: space-between; gap: 8px;
              border-top: 1px solid #2d333d; padding: 9px 0; }
.cd .cd-name { font-weight: 700; font-size: 15px; }
.cd .cd-tip { color: #9aa4b2; font-size: 12px; }
.cd .cd-side { color: #ffd166; font-size: 12px; text-transform: uppercase; margin-top: 10px; }
.cd .cd-row .btn { margin: 0; flex-shrink: 0; min-width: 70px; }
.cd .cd-msg { color: #3fb950; font-size: 13px; margin-top: 6px; }
.cd select { font-size: 16px; }   /* 16px stops iPhone from zooming in */
"

cd_ui <- function(id) {
  ns <- NS(id)
  div(class = "cd", tags$style(HTML(cd_css)),
      div(class = "card",
          div(class = "who", "Coach lab  |  Drills with Professor Hoops"),
          h3("Run a drill"),
          uiOutput(ns("panel")),
          uiOutput(ns("msg"))),
      actionButton(ns("back"), "Back", class = "btn-quiet"))
}

# player: reactive save; set_player(p) saves it; back() leaves;
# open_respec(slot): opens the stat reset screen (character_creation.R), or NULL
cd_server <- function(id, player, set_player, back, open_respec = NULL) {
  moduleServer(id, function(input, output, session) {
    msg <- reactiveVal(character(0))
    slot <- reactive({ p <- player(); w <- input$who %||% "0"; if (cd_valid_slot(p, w)) as.integer(w) else 0L })

    output$panel <- renderUI({
      p <- player(); if (is.null(p)) return(NULL)
      ns <- session$ns
      ready <- cd_ready(p)
      sq <- c(list(p), p$bench %||% list())
      who <- setNames(as.character(seq_along(sq) - 1),
                      vapply(sq, function(cr) sprintf("%s (Lv %d)", cr$name, cr$level %||% 1), ""))
      sel <- isolate(input$who); if (is.null(sel) || !(sel %in% who)) sel <- "0"
      cr <- cd_get(p, sel)
      drill_row <- function(k) {
        d <- CD_DRILLS[[k]]
        div(class = "cd-row",
            div(div(class = "cd-name", d$label), div(class = "cd-tip", d$desc)),
            tags$button(class = "btn", disabled = if (ready < 1) NA,
                        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'})", ns("drill"), k),
                        "Run"))
      }
      side_rows <- function(sd) lapply(names(CD_DRILLS)[vapply(CD_DRILLS, function(d) d$side == sd, TRUE)], drill_row)
      reset_line <- NULL
      if (exists("cc_reset_ready", mode = "function") && isTRUE(cr$custom) && !is.null(cr$base)) {
        reset_line <- if (isTRUE(cc_reset_ready(cr)) && is.function(open_respec)) {
          tags$button(class = "btn btn-sig",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'})", ns("respec"), sel),
                      paste("Reset", cr$name, "stats"))
        } else {
          div(class = "cd-tip", sprintf("Stat reset: one offense drill (%d/1) and one defense drill (%d/1) with %s unlocks it.",
                                        min(1, cr$cd_off %||% 0), min(1, cr$cd_def %||% 0), cr$name))
        }
      }
      tagList(
        div(class = "stats", sprintf("Drills ready: %d / %d. You earn one for every game you finish.", ready, CD_BANK)),
        selectInput(ns("who"), "Who practices", choices = who, selected = sel, width = "100%"),
        div(class = "cd-tip", sprintf("%s: %d offense and %d defense sessions so far.",
                                      cr$name, cr$cd_off_total %||% 0, cr$cd_def_total %||% 0)),
        if (exists("wr_coach_line", mode = "function"))
          div(class = "cd-tip", tryCatch(wr_coach_line(cr), error = function(e) NULL)),
        lapply(names(CD_SIDES), function(sd) {
          rows <- side_rows(sd)
          if (length(rows)) tagList(div(class = "cd-side", CD_SIDES[[sd]]), rows)
        }),
        if (!is.null(reset_line)) div(style = "margin-top:10px", reset_line))
    })
    output$msg <- renderUI(if (length(msg())) div(class = "cd-msg", lapply(msg(), div)))

    observeEvent(input$drill, {
      r <- cd_run(player(), slot(), as.character(input$drill))
      msg(r$lines)
      if (!identical(r$player, player())) set_player(r$player)
    })
    observeEvent(input$respec, {
      p <- player(); i <- suppressWarnings(as.integer(input$respec))
      if (is.function(open_respec) && cd_valid_slot(p, i) && isTRUE(cc_reset_ready(cd_get(p, i)))) {
        msg(character(0)); open_respec(i)
      }
    })
    observeEvent(input$back, { msg(character(0)); back() })
  })
}
