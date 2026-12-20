# ============================================================
# Court Legends  -  Trophies and achievements (its own module)
#
# Goals to chase, each with a coin reward, and a trophy case in the Coach
# Center that shows what you've earned (with the day) and what's still locked
# (with how to earn it).
#
#   Wins:       first win, 10 wins, 50 wins, win a 2v2
#   Gyms:       beat Splash, beat Blur, beat Blur without a timeout (no Rest
#               on offense or defense the whole game)
#   Big games:  win by 10 or more, come back from 6 down, win without letting
#               them score
#   Squad:      a full squad of 6, evolve a creature, reach Lv 10
#   Moments:    catch fire (on_fire.R), win a league title, settle a rivalry
#
# Trophies belong to the coach, so they stay put when you swap creatures. The
# ones about your record count right away for saves that already have them;
# the ones about a single game count from the day this file is added.
# A trophy is a goal, not a stat boost: rewards are coins only.
#
# How it plugs in: this file wraps resolve_possession() from app.R to follow
# each 1v1 game (score margin, rests, catching fire), and ta_server() checks
# for new trophies after games and whenever your save changes, and draws the
# trophy case. Take this file away and the trophies stay in the save, just out
# of sight.
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "trophies"))

TA_LIST <- list(
  first_win  = list(name = "Opening Night",    how = "Win your first game",                          coins = 25),
  wins10     = list(name = "Ten Deep",         how = "Win 10 games",                                 coins = 50),
  wins50     = list(name = "Fifty Club",       how = "Win 50 games",                                 coins = 150),
  duo_win    = list(name = "Two-Man Game",     how = "Win a 2v2",                                    coins = 40),
  splash     = list(name = "Splash Down",      how = "Beat Gym Leader Splash",                       coins = 50),
  blur       = list(name = "Caught the Blur",  how = "Beat Gym Leader Blur",                         coins = 50),
  no_timeout = list(name = "No Timeouts",      how = "Beat Blur without resting once all game",      coins = 150),
  blowout    = list(name = "Blowout",          how = "Win a 1v1 by 10 or more",                      coins = 50),
  comeback   = list(name = "Comeback Kid",     how = "Win a 1v1 after trailing by 6 or more",        coins = 75),
  shutout    = list(name = "Lockdown",         how = "Win a 1v1 without letting them score",         coins = 100),
  full_squad = list(name = "Full Bench",       how = "Have 6 creatures on your squad",              coins = 75),
  evolved    = list(name = "Glow Up",          how = "Evolve a creature",                            coins = 75),
  lv10       = list(name = "Double Digits",    how = "Get a creature to Lv 10",                      coins = 50),
  on_fire    = list(name = "Heat Check",       how = "Catch fire (3 threes in a row)",               coins = 40),
  champ      = list(name = "Champions",        how = "Win a league title",                           coins = 200),
  rival      = list(name = "Settled It",       how = "Settle a rivalry (beat your rival 3 in a row)", coins = 100)
)
TA_BLUR   <- "K"   # Gym Leader Blur
TA_SPLASH <- "X"   # Gym Leader Splash

ta_today <- function() format(Sys.Date(), "%b %d, %Y")
ta_has <- function(p, id) !is.null((p$trophies %||% list())[[id]])

# Trophies earned just by what's in the save
ta_state <- function(p) {
  crs <- c(list(p), p$bench %||% list())
  stage <- function(cr) { s <- suppressWarnings(as.integer(cr[["evo"]] %||% 0)); if (length(s) != 1 || is.na(s)) 0L else s }
  c(first_win  = (p$wins %||% 0) >= 1,
    wins10     = (p$wins %||% 0) >= 10,
    wins50     = (p$wins %||% 0) >= 50,
    splash     = TA_SPLASH %in% (p$beaten %||% character(0)),
    blur       = TA_BLUR %in% (p$beaten %||% character(0)),
    full_squad = length(crs) >= SQUAD_MAX,
    evolved    = any(vapply(crs, stage, 0L) >= 1),
    lv10       = any(vapply(crs, function(cr) as.numeric(cr$level %||% 1), 0) >= 10),
    champ      = (p$league$titles %||% 0) >= 1,
    rival      = isTRUE(p$rival$settled))
}

# Give out trophies. Returns list(p, lines)
ta_award <- function(p, ids) {
  ids <- ids[!vapply(ids, function(id) ta_has(p, id), TRUE) & ids %in% names(TA_LIST)]
  lines <- character(0)
  if (!length(ids)) return(list(p = p, lines = lines))
  tr <- p$trophies %||% list()
  for (id in ids) {
    t <- TA_LIST[[id]]
    tr[[id]] <- ta_today()
    p$coins <- (p$coins %||% 0) + t$coins
    lines <- c(lines, sprintf("TROPHY: %s! (%s) +%d coins", t$name, t$how, t$coins))
  }
  p$trophies <- tr
  list(p = p, lines = lines)
}

# ---- Following a 1v1 game ---------------------------------------------------------
# Your side is the creature without a CPU personality. The game's notes live in
# the session (not the save): rested, worst margin, caught fire.
ta_game <- function() {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s)) return(NULL)
  s$userData$ta_game
}
ta_note <- function(r, att, def, off_move, def_move) {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s) || is.null(s$userData$ta_game)) return(invisible())
  g <- s$userData$ta_game
  mine_att <- is.null(att$persona); mine_def <- is.null(def$persona)
  if (mine_att == mine_def) return(invisible())          # a sim or a 2v2 double: skip
  if ((mine_att && identical(off_move, "Rest")) || (mine_def && identical(r$def_move, "Rest"))) g$rested <- TRUE
  me <- if (mine_att) r$att else r$def; them <- if (mine_att) r$def else r$att
  g$worst <- min(g$worst %||% 0, (me$points %||% 0) - (them$points %||% 0))
  if (mine_att && isTRUE(r$fire)) g$fire <- TRUE
  s$userData$ta_game <- g
  invisible()
}

if (!isTRUE(attr(resolve_possession, "ta_wrapped"))) {
  ta_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- ta_base_possession(att, def, off_move, def_move)
    tryCatch(ta_note(r, att, def, off_move, def_move), error = function(e) NULL)
    r
  }
  attr(resolve_possession, "ta_wrapped") <- TRUE
}

# Trophies from the game that just ended
ta_from_game <- function(p, cpu, rv, g) {
  ids <- character(0)
  if (identical(rv$stage, "duo")) return("duo_win")
  if (is.null(cpu)) return(ids)
  margin <- (p$points %||% 0) - (cpu$points %||% 0)
  if (margin >= 10) ids <- c(ids, "blowout")
  if ((cpu$points %||% 0) == 0) ids <- c(ids, "shutout")
  if ((g$worst %||% 0) <= -6) ids <- c(ids, "comeback")
  if (identical(rv$opponent_id, TA_BLUR) && !isTRUE(g$rested)) ids <- c(ids, "no_timeout")
  ids
}

# ---- The trophy case ---------------------------------------------------------------
ta_case_ui <- function(p) {
  got <- names(TA_LIST)[vapply(names(TA_LIST), function(id) ta_has(p, id), TRUE)]
  div(class = "card", style = "border-color:#f2c14e",
      div(class = "who", style = "color:#f2c14e", sprintf("Trophy case  |  %d of %d", length(got), length(TA_LIST))),
      lapply(names(TA_LIST), function(id) {
        t <- TA_LIST[[id]]
        if (id %in% got)
          div(class = "shop-item", div(div(class = "name", paste0("\U0001F3C6 ", t$name)),
              div(class = "desc", sprintf("%s  |  Earned %s", t$how, p$trophies[[id]]))))
        else
          div(class = "shop-item", style = "opacity:0.55", div(div(class = "name", t$name),
              div(class = "desc", sprintf("Locked: %s  |  +%d coins", t$how, t$coins))))
      }))
}

ta_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  output$ta_card <- renderUI({ req(rv$player); ta_case_ui(rv$player) })

  # A new game: start fresh notes
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    session$userData$ta_game <- if (identical(rv$stage, "battle")) list(rested = FALSE, worst = 0, fire = FALSE) else NULL
  })

  # A game just ended
  observeEvent(rv$winner, {
    p <- rv$player
    if (is.null(p) || is.null(rv$winner)) return()
    g <- if (!is.null(session)) session$userData$ta_game else NULL
    ids <- character(0)
    if (isTRUE(g$fire)) ids <- c(ids, "on_fire")
    if (identical(rv$winner, "player"))
      ids <- c(ids, tryCatch(ta_from_game(p, if (identical(rv$stage, "duo")) NULL else rv$cpu, rv, g), error = function(e) character(0)))
    st <- tryCatch(ta_state(p), error = function(e) logical(0))
    ids <- unique(c(ids, names(st)[st]))
    out <- ta_award(p, ids)
    if (!length(out$lines)) return()
    rv$player <- out$p
    rv$summary <- c(out$lines, rv$summary)
    save_game(out$p)
  })

  # Anything else that changes the save (evolving, recruiting, the league...)
  observeEvent(rv$player, {
    p <- rv$player
    if (is.null(p) || (rv$stage %in% c("battle", "duo") && is.null(rv$winner))) return()
    st <- tryCatch(ta_state(p), error = function(e) logical(0))
    out <- ta_award(p, names(st)[st])
    if (!length(out$lines)) return()
    rv$player <- out$p
    if (rv$stage %in% c("battle", "duo")) rv$summary <- c(out$lines, rv$summary)
    else rv$dialog <- paste(out$lines, collapse = "  ")
    save_game(out$p)
  }, priority = -5)
}
