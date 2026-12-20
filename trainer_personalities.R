# ============================================================
# Court Legends  -  Living world: trainer personalities (its own module)
#
# Every roaming trainer (roaming_trainers.R) has a personality that shapes
# what they do out in the world:
#
#   - Grinder: trains hard. Some half hours they get in an extra run
#     against a wild creature at their own level, so they level up faster.
#     The extra game uses the same battle engine and the same XP rule as
#     you (a win is 40 + 5 x the other side's level, a loss 15 + 2 x it).
#   - Lazy: skips practice. Some half hours they sit out the crew's games,
#     so they slowly fall behind the others.
#   - Hot-headed: picks fights. They spot you from farther away, come back
#     at you sooner after a game or a "Not now", talk trash when they
#     challenge you, and call you out on the news board. In games they
#     play wild and take risky shots (the Hothead play style from app.R,
#     plus a lean toward threes: they fire the signature move early, rest
#     late, gamble on steals and pull up from deep).
#
# Same limits as you: a personality changes how often a trainer plays and
# what they choose, never their stats, their level rules or their moves.
# No difficulty settings.
#
# Who is what is set here (my picks, easy to change in TP_CREW below).
# Nothing new is stored in the save except two counters per trainer
# (skipped games and extra runs) for the news board.
#
# How it plugs in: roaming_trainers.R loads this file at its end and calls
# the tp_ helpers through rt_tp(). This file also wraps persona_of() from
# app.R, only for Hot-headed trainers' creatures. Take this file away and
# every trainer plays like before.
# ============================================================

TP_CREW <- c(r1 = "Grinder",     # Drifter Dex      (day)
             r2 = "Hot-headed",  # Wanderin' Wren   (day)
             r3 = "Lazy",        # Rover Rico       (day)
             r4 = "Hot-headed",  # Trailblazer Tess (day)
             r5 = "Lazy",        # Backpack Bo      (day)
             r6 = "Grinder",     # Night Owl Nia    (night)
             r7 = "Hot-headed")  # Midnight Mo      (night)
# The night crew is only two trainers, so neither one is Lazy: a skipped
# game would leave the other with nobody to play.

TP_KINDS <- list(
  "Grinder"    = list(desc = "trains hard"),
  "Lazy"       = list(desc = "skips practice"),
  "Hot-headed" = list(desc = "picks fights")
)

TP_GRIND_CHANCE <- 0.15   # Grinder: chance of an extra run in a half hour they're awake (kept modest)
TP_SKIP_CHANCE  <- 0.30   # Lazy: chance they sit out a half hour of games
TP_HOT_SIGHT    <- 5      # Hot-headed: tiles they can see you from (others: 3)
TP_HOT_COOLDOWN <- 15     # Hot-headed: minutes before they come back at you (others: 30)
TP_HOT_NEWS     <- 0.4    # Hot-headed: chance of a call-out on the news board after they win

tp_of <- function(id) {
  k <- unname(TP_CREW[id])
  if (length(k) != 1 || is.na(k)) NULL else k
}
tp_is <- function(id, kind) identical(tp_of(id), kind)

# ---- Battle choices ---------------------------------------------------
# Hot-headed trainers play the Hothead style from app.R (wild picks, fire
# the signature move right away, rest late, gamble on steals) and lean on
# threes on top of it. Only what they choose changes; stats stay the same.
TP_HOT_THREE <- 0.3   # extra lean toward threes (a Gunner's lean is 0.35)

tp_creature <- function(id, cpu) {
  if (tp_is(id, "Hot-headed") && "Hothead" %in% names(get0("PERSONAS", ifnotfound = list()))) {
    cpu$persona <- "Hothead"
    cpu$tp_hot <- TRUE
  }
  cpu
}

# cpu_pick() reads a creature's play style through persona_of(). For a
# Hot-headed trainer's creature, add the lean toward threes. Everyone else
# gets exactly what they got before.
if (exists("persona_of", mode = "function") && !isTRUE(attr(persona_of, "tp_wrapped"))) {
  tp_base_persona_of <- persona_of
  persona_of <- function(cr) {
    ps <- tp_base_persona_of(cr)
    if (isTRUE(cr$tp_hot) && is.list(ps)) ps$three <- (ps$three %||% 0) + TP_HOT_THREE
    ps
  }
  attr(persona_of, "tp_wrapped") <- TRUE
}

# ---- Who plays this half hour ------------------------------------------
# Lazy trainers sometimes sit it out. Returns the awake ids who play.
tp_who_plays <- function(awake, w) {
  keep <- character(0)
  for (id in awake) {
    if (tp_is(id, "Lazy") && runif(1) < TP_SKIP_CHANCE) {
      w$crew[[id]]$skipped <- (w$crew[[id]]$skipped %||% 0) + 1
      next
    }
    keep <- c(keep, id)
  }
  list(ids = keep, w = w)
}

# Grinders sometimes get in an extra run against a wild creature at their
# own level (like your wild games). Same engine, same XP rule.
tp_extra_runs <- function(w, awake, full = TRUE) {
  news <- character(0)
  for (id in awake) {
    if (!tp_is(id, "Grinder") || runif(1) >= TP_GRIND_CHANCE) next
    cr <- w$crew[[id]]; old <- cr$level
    me <- rt_creature(id, cr)
    wild_lvl <- max(1, cr$level + sample(c(-1, 0, 0, 1), 1))
    wild <- make_cpu(wild_lvl)
    sc <- if (full) rt_sim_full(me, wild) else rt_sim_quick(me, wild)
    won <- sc[1] > sc[2]
    cr <- rt_gain(cr, won, wild_lvl)
    attr(cr, "up") <- NULL
    cr$extra <- (cr$extra %||% 0) + 1
    w$crew[[id]] <- cr
    news <- c(news, rt_level_news(id, cr, old))   # only level-ups make the board
  }
  list(w = w, news = news)
}

# ---- Calling you out ----------------------------------------------------
tp_sight <- function(id, default) if (tp_is(id, "Hot-headed")) TP_HOT_SIGHT else default
tp_cooldown_min <- function(id, default) if (tp_is(id, "Hot-headed")) TP_HOT_COOLDOWN else default

# What they say when they challenge you. cr$vs_w = their wins against you, cr$vs_l = yours.
tp_hi <- function(id, cr, hi) {
  if (!tp_is(id, "Hot-headed")) return(hi)
  mine <- cr$vs_w %||% 0; yours <- cr$vs_l %||% 0
  if (mine > yours) return(sample(c(
    "You again? I've had your number all week. Run it.",
    "Back for another one? I'm not getting tired of beating you.",
    "I've been telling the whole road about our last game. Let's make it another."), 1))
  if (yours > mine) return(sample(c(
    "Don't walk past me. You got lucky last time and everybody knows it.",
    "I've been waiting all day for this. Rematch. Right now.",
    "You've been ducking me since that last game. Not today."), 1))
  sample(c(
    "Hey! You. Yeah, you. Let's see what that creature can actually do.",
    "I heard you think you're the best on these courts. Prove it.",
    "Stop right there. Nobody walks through here without playing me."), 1)
}

# After a crew game: a Hot-headed winner sometimes calls you out on the board
tp_after_game <- function(win_id, los_id) {
  if (!tp_is(win_id, "Hot-headed") || runif(1) >= TP_HOT_NEWS) return(character(0))
  who <- rt_first(RT_CREW[[win_id]]$name)
  sprintf("%s: \"%s\"", who, sample(c(
    "That was a warm-up. Where's the coach? I'm next.",
    "Tell the coach I'm out here waiting.",
    "Nobody on this road can stay with me. Coach, that means you too.",
    "Coach keeps walking the other way when they see me. I noticed."), 1))
}

# You said "Not now" to a Hot-headed trainer: it goes on the board
tp_ducked <- function(rv, id) {
  if (!tp_is(id, "Hot-headed") || is.null(rv$player)) return(invisible())
  p <- rv$player
  w <- rt_world(p)
  w$news <- utils::tail(c(w$news, sprintf("%s says %s ducked a game today.", rt_first(RT_CREW[[id]]$name), p$name %||% "the coach")),
                        RT_NEWS_MAX)
  p$world <- w
  rv$player <- p
  invisible()
}

# ---- The news board ------------------------------------------------------
# A short tag after the trainer's name: "(Grinder, 9 extra runs)"
tp_tag <- function(id, cr) {
  k <- tp_of(id)
  if (is.null(k)) return("")
  extra <- if (k == "Grinder" && (cr$extra %||% 0) > 0) sprintf(", %d extra run%s", cr$extra, if (cr$extra == 1) "" else "s")
           else if (k == "Lazy" && (cr$skipped %||% 0) > 0) sprintf(", skipped %d game%s", cr$skipped, if (cr$skipped == 1) "" else "s")
           else ""
  sprintf(" (%s%s)", k, extra)
}
