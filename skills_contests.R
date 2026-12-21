# ============================================================
# Court Legends  -  Skills contests (its own module)
#
# Two quick timing games, held at the gyms while they're open (8 AM to 10 PM
# in the living world). Open them from the Coach Center.
#
#   Three-point contest (Blacktop Gym)
#     10 shots. A marker slides across the meter; tap Shoot when it's in the
#     green. The last shot is the money ball (2 points). Best score: 11.
#     The green zone is wider the better your creature shoots.
#
#   Dunk contest (Riverside Gym)
#     3 dunks. Tap Jump when the marker is in the green. The judges score each
#     dunk 5 to 10 by how close to the middle you timed it. Best score: 30.
#     The green zone is wider the faster your creature is.
#
#   Rewards:  once a day for each contest, coins (5 per point for the threes,
#             2 per point for the dunks) and XP toward your next level. Play
#             again any time for practice.
#   Records:  each gym has a record to beat, set by its leader with the same
#             zone rules and a human-like hand. Beat it for the contest trophy.
#
# The zone grows with the stat and has no cap (it simply can't be wider than
# the whole meter). Numbers and the leaders' scores are placeholders.
#
# How it plugs in: sc_server() opens the contests in a pop-up window, so no
# new screen is needed. It reads the gym hours from living_world.R; without
# it, the gyms are always open. Take this file away and the contests are gone
# (your best scores stay in the save).
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "sc"))

SC_CONTESTS <- list(
  three = list(name = "Three-point contest", gym = "Blacktop Gym", leader = "Splash", leader_kind = "Blazehoop",
               leader_lv = 8, stat = "shooting", shots = 10, max = 11, coins = 5, xp = 4, button = "Shoot"),
  dunk  = list(name = "Dunk contest", gym = "Riverside Gym", leader = "Blur", leader_kind = "Swishtail",
               leader_lv = 12, stat = "speed", shots = 3, max = 30, coins = 2, xp = 2, button = "Jump")
)
SC_HAND <- 0.10   # how far off a leader's timing usually lands (sets the records)

sc_zone <- function(cr, k) {
  st <- cr[[SC_CONTESTS[[k]]$stat]] %||% 50
  if (k == "three") 0.04 + st / 2000 else 0.03 + st / 2200
}

# One attempt: pos is where the marker was (0 to 1). Returns points.
sc_score <- function(k, pos, zone, shot) {
  d <- abs(pos - 0.5)
  if (k == "three") {
    if (d > zone) return(0)
    if (shot == SC_CONTESTS$three$shots) 2 else 1
  } else {
    if (d > zone) return(5)
    as.numeric(10 - floor(4 * d / zone))
  }
}

# A leader's record: the score they'd get on average with the same rules and a
# steady, human-like hand (their timing lands within about SC_HAND of the middle)
sc_record <- function(k) {
  c0 <- SC_CONTESTS[[k]]
  cpu <- make_cpu(c0$leader_lv, kind = c0$leader_kind)
  z <- sc_zone(cpu, k)
  d <- seq(-0.5, 0.5, length.out = 2001)
  w <- dnorm(d, 0, SC_HAND); w <- w / sum(w)
  round(sum(vapply(seq_len(c0$shots), function(i)
    sum(w * vapply(d, function(x) sc_score(k, 0.5 + x, z, i), 0)), 0)))
}
SC_RECORDS <- list(three = NULL, dunk = NULL)   # worked out the first time they're needed

sc_rec <- function(k) {
  if (is.null(SC_RECORDS[[k]])) SC_RECORDS[[k]] <<- sc_record(k)
  SC_RECORDS[[k]]
}

sc_open_now <- function(rv) isTRUE(lw_call("lw_gyms_open", TRUE, rv))
sc_day <- function() format(Sys.Date(), "%Y-%m-%d")

# ---- The pop-up --------------------------------------------------------------------
SC_CSS <- "
.sc-bar { position: relative; height: 26px; border-radius: 13px; background: #2e2e33; margin: 14px 0; overflow: hidden; }
.sc-zone { position: absolute; top: 0; bottom: 0; background: #3fb950; opacity: 0.85; }
.sc-mid { position: absolute; top: 0; bottom: 0; left: 50%; width: 2px; margin-left: -1px; background: #ffd166; }
.sc-mark { position: absolute; top: 2px; width: 10px; height: 22px; margin-left: -5px; border-radius: 4px; background: #ffffff;
           animation: sc-slide 1.15s linear infinite alternate; }
@keyframes sc-slide { from { left: 0%; } to { left: 100%; } }
"
SC_JS <- "
function scTap() {
  var bar = document.getElementById('sc-bar'), mk = document.getElementById('sc-mark');
  if (!bar || !mk) return;
  var b = bar.getBoundingClientRect(), m = mk.getBoundingClientRect();
  var pos = ((m.left + m.width / 2) - b.left) / b.width;
  Shiny.setInputValue('sc_shot', { pos: pos, n: Math.random() }, { priority: 'event' });
}
"

sc_menu_ui <- function(p, rv) {
  open <- sc_open_now(rv)
  tagList(
    div(class = "stats", if (open) "The gyms are open. Pick a contest." else "The gyms are closed for the night (open 8 AM to 10 PM)."),
    lapply(names(SC_CONTESTS), function(k) {
      c0 <- SC_CONTESTS[[k]]; me <- p$sc[[k]] %||% list()
      paid <- identical(me$day, sc_day())
      div(class = "shop-item",
          div(div(class = "name", sprintf("%s  (%s)", c0$name, c0$gym)),
              div(class = "desc", sprintf("Record: %s, %d  |  Your best: %s  |  %s",
                                          c0$leader, sc_rec(k), if (is.null(me$best)) "none yet" else me$best,
                                          if (paid) "Rewards done for today (practice only)" else "Rewards ready today"))),
          if (open) tags$button(class = "btn", "Enter",
                                onclick = sprintf("Shiny.setInputValue('sc_go', '%s', {priority:'event'})", k)))
    }))
}

sc_run_ui <- function(p, run) {
  c0 <- SC_CONTESTS[[run$k]]
  z <- run$zone
  done <- run$i > c0$shots
  tagList(
    div(class = "stats", sprintf("%s with %s  |  %s %d of %d  |  Score %d",
                                 c0$name, p$name, if (run$k == "three") "Shot" else "Dunk",
                                 min(run$i, c0$shots), c0$shots, as.integer(run$score))),
    if (!done) tagList(
      div(id = "sc-bar", class = "sc-bar",
          div(class = "sc-zone", style = sprintf("left:%.1f%%; width:%.1f%%", 100 * max(0, 0.5 - z), 100 * min(1, 2 * z))),
          div(class = "sc-mid"),
          div(id = "sc-mark", class = "sc-mark")),
      if (run$k == "three" && run$i == c0$shots) div(class = "stats", "Money ball: worth 2."),
      tags$button(class = "btn btn-sig", c0$button, onclick = "scTap()")),
    if (length(run$log)) div(class = "summary", lapply(rev(run$log), div)))
}

sc_server <- function(input, output, rv) {
  output$sc_body <- renderUI({
    p <- rv$player
    req(p)
    tagList(tags$style(HTML(SC_CSS)), tags$script(HTML(SC_JS)),
            if (is.null(rv$sc_run)) sc_menu_ui(p, rv) else sc_run_ui(p, rv$sc_run))
  })

  observeEvent(input$sc_open, {
    if (is.null(rv$player)) return()
    rv$sc_run <- NULL
    showModal(modalDialog(uiOutput("sc_body"), title = "Skills contests", easyClose = FALSE, size = "m",
                          footer = tagList(
                            tags$button(class = "btn btn-quiet", "Contests",
                                        onclick = "Shiny.setInputValue('sc_menu', Math.random(), {priority:'event'})"),
                            modalButton("Close"))))
  })

  observeEvent(input$sc_menu, { rv$sc_run <- NULL })

  observeEvent(input$sc_go, {
    k <- input$sc_go
    p <- rv$player
    if (is.null(p) || !(k %in% names(SC_CONTESTS)) || !sc_open_now(rv)) return()
    rv$sc_run <- list(k = k, i = 1, score = 0, zone = sc_zone(p, k), log = character(0))
  })

  observeEvent(input$sc_shot, {
    run <- rv$sc_run
    p <- rv$player
    if (is.null(run) || is.null(p)) return()
    c0 <- SC_CONTESTS[[run$k]]
    if (run$i > c0$shots) return()
    pos <- suppressWarnings(as.numeric(input$sc_shot$pos))
    if (length(pos) != 1 || is.na(pos)) return()
    pts <- sc_score(run$k, max(0, min(1, pos)), run$zone, run$i)
    run$score <- run$score + pts
    run$log <- c(run$log, if (run$k == "three") {
      if (pts > 0) sprintf("Shot %d: SPLASH (+%d)", run$i, pts) else sprintf("Shot %d: rims out", run$i)
    } else sprintf("Dunk %d: the judges say %d", run$i, pts))
    run$i <- run$i + 1
    if (run$i > c0$shots) {
      me <- p$sc[[run$k]] %||% list()
      lines <- sprintf("Final score: %d.", as.integer(run$score))
      if (is.null(me$best) || run$score > me$best) { me$best <- run$score; lines <- c(lines, "New personal best!") }
      if (run$score > sc_rec(run$k) && !isTRUE(me$trophy)) {
        me$trophy <- TRUE
        lines <- c(lines, sprintf("You beat %s's record! The %s trophy is yours.", c0$leader, c0$name))
      }
      if (!identical(me$day, sc_day())) {
        me$day <- sc_day()
        coins <- as.integer(c0$coins * run$score); xp <- as.integer(c0$xp * run$score)
        p$coins <- (p$coins %||% 0) + coins; p$xp <- (p$xp %||% 0) + xp
        lines <- c(lines, sprintf("+%d coins, +%d XP toward the next level.", coins, xp))
      } else lines <- c(lines, "Practice round (today's rewards are done).")
      p$sc <- p$sc %||% list(); p$sc[[run$k]] <- me
      run$log <- c(run$log, lines)
      rv$player <- p
      save_game(p)
    }
    rv$sc_run <- run
  })
}

# The trophies show on your Coach Center card
if (!isTRUE(attr(hub_card, "sc_wrapped"))) {
  sc_base_hub_card <- hub_card
  hub_card <- function(p) {
    card <- sc_base_hub_card(p)
    won <- names(SC_CONTESTS)[vapply(names(SC_CONTESTS), function(k) isTRUE(p$sc[[k]]$trophy), TRUE)]
    if (!length(won)) return(card)
    tagAppendChild(card, div(class = "stats", paste("Contest trophies:", paste(vapply(won, function(k) SC_CONTESTS[[k]]$name, ""), collapse = ", "))))
  }
  attr(hub_card, "sc_wrapped") <- TRUE
}
