# ============================================================
# Court Legends  -  AI grudges (its own module)
#
# CPU trainers remember you between games. Beat a trainer and score 6 or more
# points with one kind of shot, and they hold a grudge about it:
#
#   - Before the next tip-off against them, they call it out:
#       Kid Kev: "You torched me with threes last time (9 points). I'm closing
#       out hard tonight."
#   - In that game they lean on the defense that answers it, the same way a
#     rival plays the scouting report: Contest against jumpers and threes,
#     Block against drives. They play it about half the time, and only when
#     they have the stamina for it.
#
# Mix it up and the grudge moves to whatever burned them this time. Lose to
# them and they've had their payback: the grudge is gone.
#
# Same limits as you: a grudge changes what they choose on defense, never their
# stats or their level. No difficulty settings. Grudges are kept for named
# trainers in 1v1 games (Rookie Rae, gym trainers, roaming trainers). Wild
# creatures, league teams (they get a fresh lineup every game) and your rival
# (who already studies your tape) don't keep one.
#
# How it plugs in: this file wraps resolve_possession() (to count where your
# points came from) and persona_line() (the call-out) from app.R. start_battle()
# calls ag_cpu() and end_battle() calls ag_after(). Take this file away and
# trainers forget everything.
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "grudges"))

AG_MIN_PTS <- 6   # points from one kind of shot that start a grudge

AG_WORDS <- list(
  Three  = list(shot = "threes",  plan = "I'm closing out hard tonight."),
  Jumper = list(shot = "jumpers", plan = "I'm getting a hand in your face all night."),
  Drive  = list(shot = "drives",  plan = "I'm walling off the rim tonight.")
)

# Which kind of shot a move is: Three, Jumper or Drive (the keys of COUNTER)
ag_kind <- function(cr, off_move) {
  if (identical(off_move, "Sig")) {
    s <- sig_moves[[kind_of(cr)]]
    if (is.null(s)) return(NULL)
    return(if ((s$pts %||% 0) >= 3) "Three" else if (identical(s$stat, "shooting")) "Jumper" else "Drive")
  }
  k <- lo_call("lo_like", off_move, off_move)   # a learned move reads like the move it's based on
  if (k %in% names(COUNTER)) k else NULL
}

# Count made points by kind of shot, for the creature with the ball
ag_after_possession <- function(before, r, off_move) {
  a <- r$att
  if (is.null(a)) return(r)
  tally <- a$ag_game %||% list()
  if ((before$points %||% 0) < (a$ag_mark %||% 0)) tally <- list()   # a new game started
  if (isTRUE(r$made)) {
    k <- ag_kind(before, off_move)
    gained <- (a$points %||% 0) - (before$points %||% 0)
    if (!is.null(k) && gained > 0) tally[[k]] <- (tally[[k]] %||% 0) + gained
  }
  a$ag_game <- tally
  a$ag_mark <- a$points %||% 0
  r$att <- a
  r
}

if (!isTRUE(attr(resolve_possession, "ag_wrapped"))) {
  ag_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- ag_base_possession(att, def, off_move, def_move)
    tryCatch(ag_after_possession(att, r, off_move), error = function(e) r)
  }
  attr(resolve_possession, "ag_wrapped") <- TRUE
}

# At tip-off: a trainer with a grudge plays the answer and says so.
# Called from start_battle() with the new CPU, your creature and the trainer.
ag_cpu <- function(cpu, p, trainer, rival = FALSE) {
  if (is.null(trainer) || isTRUE(rival) || !is.null(cpu$counter)) return(cpu)
  g <- (p$grudges %||% list())[[trainer]]
  if (is.null(g) || is.null(AG_WORDS[[g$move]])) return(cpu)
  w <- AG_WORDS[[g$move]]
  cpu$counter <- g$move   # cpu_def_pick() plays COUNTER[[move]] about half the time
  cpu$ag_line <- sprintf("%s: \"You torched me with %s last time (%d points). %s\"",
                         trainer, w$shot, g$pts, w$plan)
  cpu
}

# After a 1v1 game against a named trainer. Returns list(p, lines).
ag_after <- function(p, trainer, won, rival = FALSE) {
  tally <- p$ag_game %||% list()
  p$ag_game <- NULL; p$ag_mark <- NULL
  if (is.null(trainer) || isTRUE(rival)) return(list(p = p, lines = character(0)))
  gr <- p$grudges %||% list()
  had <- gr[[trainer]]
  lines <- character(0)
  if (!won) {
    if (!is.null(had)) lines <- sprintf("%s got their payback. The grudge is over.", trainer)
    gr[[trainer]] <- NULL
  } else {
    pts <- unlist(tally)
    if (length(pts) && max(pts) >= AG_MIN_PTS) {
      k <- names(pts)[which.max(pts)]
      gr[[trainer]] <- list(move = k, pts = as.integer(max(pts)), day = format(Sys.Date(), "%b %d"))
      lines <- sprintf("%s: \"%d points on %s? I won't forget that.\"", trainer, as.integer(max(pts)), AG_WORDS[[k]]$shot)
    } else {
      gr[[trainer]] <- NULL
    }
  }
  p$grudges <- if (length(gr)) gr else NULL
  list(p = p, lines = lines)
}

# The call-out shows with the scouting report at tip-off
if (!isTRUE(attr(persona_line, "ag_wrapped"))) {
  ag_base_persona <- persona_line
  persona_line <- function(cr) c(cr$ag_line, ag_base_persona(cr))
  attr(persona_line, "ag_wrapped") <- TRUE
}
