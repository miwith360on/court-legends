# ============================================================
# Court Legends  -  Played today (its own module)
#
# Once you've played a CPU trainer (win or lose), they stop calling you out
# every time you walk past them. The rule, for every trainer in the game:
#
#   - Walking by: a trainer you already played today leaves you alone.
#     That covers the roaming crew and every trainer who calls you out
#     from their line of sight (towns, routes, gyms, the Warehouse...).
#   - Talking: walk up and press A (or bump into them) and they'll still
#     play you. That's how you get a rematch.
#   - Next day: they can call you out again. The day turns at 8 AM your
#     time, like the Gear shop and HORSE, so a night game at 11 PM still
#     counts as "today" until the morning.
#
# State lives in the save as p$pd_played: one entry per trainer you played,
# holding the day of the game. Only today's entries are kept.
#
# How it plugs in: three lines in app.R (load this file, skip a played
# trainer in check_trainers(), mark the trainer in end_battle()), and
# roaming_trainers.R asks pd_quiet() before a roamer calls you out.
# Take this file away and everything works like before.
#
# Testing on your laptop (RStudio only, ignored on shinyapps.io):
#   options(cl_test_clock = "07:59")   # living_world.R's fake clock works here too
# ============================================================

PD_DAY_TURN <- 8   # the trainers' day turns at 8 AM local time

# Local wall-clock time, as a POSIXct in UTC (rv$tz = minutes behind UTC)
pd_local <- function(rv, at = NULL) {
  if (is.null(at) && exists("lw_now", mode = "function")) {
    t <- tryCatch(lw_now(rv), error = function(e) NULL)   # honors the fake test clock (living_world.R)
    if (!is.null(t)) return(as.POSIXct(t))
  }
  tz <- suppressWarnings(as.numeric(rv$tz %||% 0))
  if (!length(tz) || !is.finite(tz)) tz <- 0
  at <- at %||% as.numeric(Sys.time())
  as.POSIXct(as.numeric(at) - tz * 60, origin = "1970-01-01", tz = "UTC")
}

# The trainers' day: before 8 AM it's still yesterday
pd_day <- function(rv, at = NULL) format(pd_local(rv, at) - PD_DAY_TURN * 3600, "%Y-%m-%d", tz = "UTC")

# Record a game with a trainer. key = a TRAINERS id, or "rt:<id>" for a roamer. Returns p.
pd_mark <- function(rv, p, key) {
  if (is.null(p) || is.null(key) || !nzchar(key)) return(p)
  today <- pd_day(rv)
  m <- p$pd_played %||% list()
  m <- m[vapply(m, function(d) identical(d, today), logical(1))]   # drop older days
  m[[key]] <- today
  p$pd_played <- m
  p
}

# TRUE if you already played this trainer today, so they stay quiet on a walk-by.
# at: an older game's time (seconds), for saves from before this file.
pd_quiet <- function(rv, key, at = NULL) {
  today <- pd_day(rv)
  if (identical(rv$player$pd_played[[key]], today)) return(TRUE)
  !is.null(at) && is.numeric(at) && at > 0 && identical(pd_day(rv, at), today)
}
