# ============================================================
# Court Legends  -  2v2 combo plays (its own module)
#
# Team moves your 2v2 duo unlocks by playing together. Every finished 2v2 adds
# one game of chemistry to that pair (your active creature and your partner).
#
#   Pick-and-roll   3 games together. The ball handler sets a screen and the
#                   other one rolls to the rim for a drive.
#   Give-and-go     6 games together. The ball handler passes, cuts, gets it
#                   right back and finishes at the rim.
#   Alley-oop       10 games together. A lob for a slam. The biggest boost,
#                   but a defender who goes for the Block can swat a lob, so
#                   against a Block it only gets half.
#
# Each combo costs both of you 10 stamina (plus the drive's own cost) and uses
# your possession. The finisher's drive counts as if its speed were higher:
#   20 + 5 x log2(1 + games together / 5)
# so 3 games is about +23 and 10 games about +28. It keeps growing the more
# they play, more slowly as it goes (no cap). A normal Pass is +16.
#
# Same rule for everyone: chemistry comes from games played together, so the
# CPU's pickup duos (strangers who just met) don't have any combos yet.
#
# Where you see it: combo buttons on your ball in the classic 2v2 screen, and
# the chemistry for this pair under them. (The Game Boy 2v2 screen doesn't show
# them yet.) Names and numbers are placeholders.
#
# How it plugs in: co_buttons() is called from the 2v2 controls in app.R, and
# co_server() (started after to_defense() in app.R) runs the combo possession
# with the game's own resolve_possession(). Take this file away and the duo
# plays like before (chemistry stays in the save).
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "co_chem"))

CO_COMBOS <- list(
  pnr = list(name = "Pick-and-roll", games = 3,  finisher = "partner", extra = 0,
             line = "%s sets the screen and %s rolls to the rim!"),
  gng = list(name = "Give-and-go",   games = 6,  finisher = "handler", extra = 4,
             line = "%s gives it to %s, cuts, and gets it right back!"),
  oop = list(name = "Alley-oop",     games = 10, finisher = "partner", extra = 10, lob = TRUE,
             line = "%s throws the lob for %s!")
)
CO_COST <- 10

co_key <- function(a, b) paste(sort(c(a$name %||% "?", b$name %||% "?")), collapse = " + ")
co_games <- function(p, tm) as.numeric((p$co_chem %||% list())[[co_key(tm[[1]], tm[[2]])]] %||% 0)
co_boost <- function(games) 20 + 5 * log2(1 + games / 5)

co_ready <- function(p, tm) {
  g <- co_games(p, tm)
  names(CO_COMBOS)[vapply(CO_COMBOS, function(c0) g >= c0$games, TRUE)]
}

# Buttons under the 2v2 offense buttons (your ball, before a pass)
co_buttons <- function(rv) {
  p <- rv$player; tm <- rv$team
  if (is.null(p) || is.null(tm) || length(tm) < 2 || isTRUE(rv$duo_assist)) return(NULL)
  g <- co_games(p, tm)
  i <- rv$duo_sel; h <- tm[[i]]; o <- tm[[3 - i]]
  ready <- co_ready(p, tm)
  nxt <- Filter(function(c0) g < c0$games, CO_COMBOS)
  b <- round(co_boost(g))
  div(style = "margin-top:6px",
      lapply(ready, function(k) {
        c0 <- CO_COMBOS[[k]]
        fin <- if (c0$finisher == "handler") h else o
        tags$button(class = "btn btn-sig",
                    sprintf("%s: %s finishes (+%d, both -%d stamina)", c0$name, fin$name, b + c0$extra, CO_COST),
                    onclick = sprintf("Shiny.setInputValue('co_act', '%s:' + Math.random(), {priority:'event'})", k))
      }),
      div(class = "stats", sprintf("Chemistry: %s have played %d 2v2 game%s together.%s",
                                   co_key(tm[[1]], tm[[2]]), as.integer(g), if (g == 1) "" else "s",
                                   if (length(nxt)) sprintf(" %s unlocks at %d.", nxt[[1]]$name, nxt[[1]]$games) else "")))
}

# team_pts, target, duo_check_end and to_defense come from app.R's server
co_server <- function(input, output, rv, team_pts, target, duo_check_end, to_defense) {
  observeEvent(input$co_act, {
    if (!identical(rv$stage, "duo") || !is.null(rv$winner) || !identical(rv$phase, "offense") || isTRUE(rv$duo_assist)) return()
    k <- sub(":.*$", "", input$co_act %||% "")
    c0 <- CO_COMBOS[[k]]
    tm <- rv$team; cp <- rv$cpus; p <- rv$player
    if (is.null(c0) || !(k %in% co_ready(p, tm))) return()
    i <- rv$duo_sel
    j <- if (c0$finisher == "handler") i else 3 - i
    drive_cost <- moves$Drive$cost
    if (tm[[i]]$stamina < CO_COST || tm[[3 - i]]$stamina < CO_COST || tm[[j]]$stamina < CO_COST + drive_cost) {
      rv$log <- c(sprintf("Too tired to run the %s.", tolower(c0$name)), rv$log)
      return()
    }
    for (q in 1:2) tm[[q]]$stamina <- tm[[q]]$stamina - CO_COST

    dm <- cpu_def_pick(cp[[j]], list(my = team_pts(cp), opp = team_pts(tm), target = target, read = rv$read_off))
    dm <- ds_call("ds_cpu_def", dm, cp[[j]], dm)
    rv$read_off[["Drive"]] <- (rv$read_off[["Drive"]] %||% 0) + 1
    b <- co_boost(co_games(p, tm)) + c0$extra
    if (isTRUE(c0$lob) && identical(as.character(ds_call("ds_spec", NULL, dm)$base %||% dm), "Block")) b <- b / 2

    shooter <- tm[[j]]
    shooter$speed <- shooter$speed + b
    r <- resolve_possession(shooter, cp[[j]], "Drive", dm)
    shooter <- r$att
    shooter$speed <- shooter$speed - b
    shooter$train$stamina <- shooter$train$stamina + 1
    if (!is.na(r$made)) shooter$train$speed <- shooter$train$speed + 3 + (if (isTRUE(r$made)) 1 else 0)
    shooter <- wr_call("wr_play", shooter, shooter, r, "off")
    tm[[j]] <- shooter; cp[[j]] <- r$def
    for (q in 1:2) cp[[q]] <- ds_call("ds_tick", cp[[q]], cp[[q]], q == j && !is.null(r$spec))
    rv$team <- tm; rv$cpus <- cp

    intro <- sprintf(c0$line, tm[[i]]$name, tm[[3 - i]]$name)   # the handler, then the other one
    rv$log <- c(paste0(toupper(c0$name), "! ", intro, " ", r$msg), rv$log)
    if (duo_check_end()) return()
    rv$duo_assist <- FALSE
    if (!isTRUE(r$oreb)) to_defense() else rv$duo_sel <- j
  })

  # Every finished 2v2 adds a game of chemistry for the pair
  observeEvent(rv$winner, {
    if (!identical(rv$stage, "duo") || is.null(rv$winner) || is.null(rv$player) || length(rv$team) < 2) return()
    p <- rv$player
    key <- co_key(rv$team[[1]], rv$team[[2]])
    before <- co_games(p, rv$team)
    ch <- p$co_chem %||% list()
    ch[[key]] <- before + 1
    p$co_chem <- ch
    new <- Filter(function(c0) before < c0$games && before + 1 >= c0$games, CO_COMBOS)
    if (length(new)) rv$summary <- c(rv$summary, sprintf("COMBO UNLOCKED: %s and %s can run the %s now!",
                                                         rv$team[[1]]$name, rv$team[[2]]$name, new[[1]]$name))
    rv$player <- p
    save_game(p)
  })
}
