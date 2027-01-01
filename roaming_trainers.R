# ============================================================
# Court Legends  -  Living world, stage 2: roaming trainers (its own module)
#
# A crew of trainers lives out in the world on their own:
#
#   - They walk around the towns and routes by themselves. Every 30
#     minutes each one heads somewhere new (Rookie Town, Route 1,
#     Blacktop City, Route 2 or Riverside), and while you're on the same
#     map you can watch them wander a step at a time.
#   - When one spots you (a few tiles away in a straight line), or you
#     walk up to one, they challenge you. You can say "Not now". After a
#     "Not now", that trainer leaves you alone for 30 minutes. After a game
#     (win or lose), they don't call you out again until the next day
#     (played_today.R); walk up and talk to them for a rematch anytime.
#   - They train on their own, even while you're away. Every 30 minutes
#     the trainers who are awake pair up and play each other with the same
#     battle engine you use, and earn XP by the same rule as you
#     (a win is 40 + 5 x the other side's level, a loss 15 + 2 x it).
#     They level up and evolve by the same rules as you. No shortcuts.
#   - Their creatures keep real-life hours (living_world.R): trainers with
#     day creatures are out 6 AM to 8 PM and go home at night; the night
#     crew (Glasshog, Zoomander) only comes out at night. Rain keeps them
#     off the outdoor courts.
#   - World news: results and level-ups go on the news board at the Coach
#     Center ("Rover Rico beat Drifter Dex 11-8. Rico's Slamodon is now
#     Lv 12"). Come back after a while and you get a "while you were away"
#     summary.
#   - Your rival keeps training too: each full day you're away, your
#     rival's level edge goes up by 1 (at most +2 per time away). Beat
#     them and it comes back down, like before.
#
#   - Personalities (trainer_personalities.R): Grinders get extra runs,
#     Lazy ones skip games, Hot-headed ones pick fights. Without that file
#     everyone plays like before.
#
# State lives in the save as p$world (moved with the coach on swaps).
# Old saves and export codes without it start a fresh crew at about your
# level. If this file is missing or breaks, nobody roams, and the game
# plays exactly like stage 1.
#
# Testing on your laptop (RStudio only, ignored on shinyapps.io):
#   options(cl_test_away_hours = 30)   # next time you load a save, pretend you were gone 30 hours
#   options(cl_test_away_hours = NULL)
# ============================================================

RT_SLOT_MIN     <- 30    # every 30 minutes: awake trainers play a game and pick a new spot
RT_STEP_SEC     <- 5     # while you watch, each trainer on your map takes a step this often
RT_SIGHT        <- 3     # tiles they can see you from (straight line)
RT_COOLDOWN_MIN <- 30    # after a game or a "Not now", they leave you alone this long
RT_AWAY_MAX_DAYS <- 7    # catch-up after time away counts at most this many days
RT_FULL_SIM_SLOTS <- 48  # the last 24 hours away use the full battle engine; older time uses a quick sim
RT_NEWS_MAX     <- 12
RT_RIVAL_MAX    <- 2     # most your rival's level edge can grow in one time away

RT_MAPS <- c("town", "route1", "city", "route2", "riverside")
RT_FLOOR <- c(".", "#", "g", "c", "k")      # tiles a trainer can stand on
RT_COURT <- c("c", "k")                      # outdoor court tiles (rain closes them)

# The crew. Names, creatures and jerseys are placeholders until Q picks his own.
RT_CREW <- list(
  r1 = list(name = "Drifter Dex",      kind = "Swishtail",  style = "speed",   jersey = "#e07a12", lvl = 0,
            hi = "Yo coach! I've been walking these routes all day looking for a run."),
  r2 = list(name = "Wanderin' Wren",   kind = "Blazehoop",  style = "shooter", jersey = "#9b5de5", lvl = 1,
            hi = "I shoot on every court in this world. Yours is next."),
  r3 = list(name = "Rover Rico",       kind = "Dunkadon",   style = NULL,      jersey = "#3fb950", lvl = 0,
            hi = "Big man coming through! Got time for a game?"),
  r4 = list(name = "Trailblazer Tess", kind = "Rimrattler", style = NULL,      jersey = "#d4537e", lvl = -1,
            hi = "I play anybody I run into. Today that's you."),
  r5 = list(name = "Backpack Bo",      kind = "Blazehoop",  style = NULL,      jersey = "#378add", lvl = -1,
            hi = "Hold my bag. Actually no, I need it. Let's hoop!"),
  r6 = list(name = "Night Owl Nia",    kind = "Zoomander",  style = "speed",   jersey = "#2a2f5a", lvl = 1,
            hi = "Couldn't sleep. Zoomander never does. Run it?"),
  r7 = list(name = "Midnight Mo",      kind = "Glasshog",   style = NULL,      jersey = "#4b4b6e", lvl = 0,
            hi = "The courts are all mine after dark. Unless you want one.")
)

rt_test_opt <- function(name) if (isTRUE(get0("IS_HOSTED", ifnotfound = FALSE))) NULL else getOption(name)
rt_now <- function() as.numeric(Sys.time())
rt_first <- function(n) sub("^.* ", "", n)   # "Rover Rico" -> "Rico"
# Call a trainer_personalities.R helper if it loaded. If it didn't, or the helper errors, use the default.
rt_tp <- function(f, default, ...) {
  if (!exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}

# ---- Creatures keep real-life hours -------------------------------
rt_night_kind <- function(kind) {
  nk <- get0("LW_NIGHT_KINDS", ifnotfound = c("Glasshog", "Zoomander"))
  kind %in% nk
}
# Is this trainer out at this local hour?
rt_awake_at <- function(id, hour) {
  if (!isTRUE(get0("LW_ON", ifnotfound = FALSE))) return(TRUE)   # no world clock: everyone's always out
  ds <- get0("LW_DAY_START", ifnotfound = 6); ns <- get0("LW_NIGHT_START", ifnotfound = 20)
  night <- hour >= ns || hour < ds
  if (rt_night_kind(RT_CREW[[id]]$kind)) night else !night
}
rt_local_hour <- function(epoch, tz) {
  tz <- suppressWarnings(as.numeric(tz %||% 0)); if (!length(tz) || !is.finite(tz)) tz <- 0
  ((epoch - tz * 60) %% 86400) / 3600
}
# The hour on the world clock right now (respects stage 1's test clock)
rt_hour_now <- function(rv) {
  if (isTRUE(get0("LW_ON", ifnotfound = FALSE)) && exists("lw_hour", mode = "function"))
    return(tryCatch(lw_hour(rv), error = function(e) rt_local_hour(rt_now(), rv$tz)))
  rt_local_hour(rt_now(), rv$tz)
}
rt_raining <- function(rv) isTRUE(get0("LW_ON", ifnotfound = FALSE)) && exists("lw_raining", mode = "function") &&
  isTRUE(tryCatch(lw_raining(rv), error = function(e) FALSE))

# ---- The crew's records (kept in the save) -------------------------
rt_new_world <- function(p, now = rt_now()) {
  base <- p$level %||% 1
  crew <- lapply(RT_CREW, function(m) list(level = max(1, base + m$lvl), xp = 0, wins = 0, losses = 0,
                                            vs_w = 0, vs_l = 0, last_vs = 0))
  list(v = 1, t = now, crew = crew, news = character(0))
}
rt_world <- function(p) {
  w <- p$world
  if (is.null(w) || !is.list(w$crew)) return(rt_new_world(p))
  for (id in names(RT_CREW)) if (is.null(w$crew[[id]])) w$crew[[id]] <- rt_new_world(p)$crew[[id]]   # a crew member added later
  w$news <- as.character(w$news %||% character(0))
  w
}

# The roaming trainer's creature, built at their level by the same rules as everyone
rt_creature <- function(id, cr) {
  m <- RT_CREW[[id]]
  cpu <- make_cpu(cr$level, kind = m$kind, style = m$style)
  rt_tp("tp_creature", cpu, id, cpu)   # Hot-headed: risky shots (trainer_personalities.R)
}

# XP and level-ups: the same formula the player uses (finish_battle)
rt_gain <- function(cr, won, opp_level) {
  cr$xp <- cr$xp + if (won) 40 + 5 * opp_level else 15 + 2 * opp_level
  up <- 0
  while (cr$xp >= xp_needed(cr$level)) { cr$xp <- cr$xp - xp_needed(cr$level); cr$level <- cr$level + 1; up <- up + 1 }
  attr(cr, "up") <- up
  cr
}
rt_level_news <- function(id, cr, old_level) {
  if (cr$level <= old_level) return(character(0))
  old <- tryCatch(rt_creature(id, list(level = old_level))$name, error = function(e) RT_CREW[[id]]$kind)
  new <- tryCatch(rt_creature(id, cr)$name, error = function(e) RT_CREW[[id]]$kind)
  who <- rt_first(RT_CREW[[id]]$name)
  if (!identical(old, new)) sprintf("%s's %s evolved into %s! Now Lv %d.", who, old, new, cr$level)
  else sprintf("%s's %s is now Lv %d.", who, new, cr$level)
}

# ---- Games between trainers --------------------------------------
# The full battle engine, CPU against CPU (same picks and odds as yours)
rt_sim_full <- function(a, b, target = 11) {
  t <- list(a, b)
  for (i in 1:2) { t[[i]]$points <- 0; t[[i]]$stamina <- t[[i]]$max_stamina; t[[i]]$sig_used <- FALSE }
  ball <- sample(1:2, 1)
  for (n in 1:600) {
    o <- ball; d <- 3 - ball
    att <- t[[o]]; def <- t[[d]]
    om <- cpu_pick(att, def, list(my = att$points, opp = def$points, target = target))
    dm <- cpu_def_pick(def, list(my = def$points, opp = att$points, target = target))
    dm <- ds_call("ds_cpu_def", dm, def, dm)
    r  <- resolve_possession(att, def, as.character(om), as.character(dm))
    t[[o]] <- r$att
    t[[d]] <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
    if (identical(as.character(om), "Sig")) t[[o]]$sig_used <- TRUE
    if (t[[o]]$points >= target) break
    if (!isTRUE(r$oreb)) ball <- d
  }
  s <- c(t[[1]]$points, t[[2]]$points)
  if (s[1] == s[2]) s[sample(1:2, 1)] <- s[1] + 1
  s
}
# Quick version for long stretches away: odds from the same overall ratings
rt_sim_quick <- function(a, b, target = 11) {
  pa <- plogis((ovr(a) - ovr(b)) / 6)
  loser <- sample(3:(target - 1), 1)
  if (runif(1) < pa) c(target, loser) else c(loser, target)
}

# One 30-minute block of the world: awake trainers pair up and play
rt_play_slot <- function(w, hour, full = TRUE) {
  awake <- Filter(function(id) rt_awake_at(id, hour), names(RT_CREW))
  tp <- rt_tp("tp_who_plays", list(ids = awake, w = w), awake, w)   # Lazy ones sit some out (trainer_personalities.R)
  players <- tp$ids; w <- tp$w
  ex <- rt_tp("tp_extra_runs", list(w = w, news = character(0)), w, awake, full)   # Grinders get extra runs (trainer_personalities.R)
  w <- ex$w
  if (length(players) < 2) return(list(w = w, news = ex$news, games = 0))
  awake <- players[sample.int(length(players))]
  news <- ex$news; games <- 0
  for (k in seq(1, length(awake) - 1, by = 2)) {
    ia <- awake[k]; ib <- awake[k + 1]
    A <- w$crew[[ia]]; B <- w$crew[[ib]]
    ca <- rt_creature(ia, A); cb <- rt_creature(ib, B)
    sc <- if (full) rt_sim_full(ca, cb) else rt_sim_quick(ca, cb)
    a_won <- sc[1] > sc[2]
    la <- A$level; lb <- B$level
    A <- rt_gain(A, a_won, lb); B <- rt_gain(B, !a_won, la)
    if (a_won) { A$wins <- A$wins + 1; B$losses <- B$losses + 1 } else { B$wins <- B$wins + 1; A$losses <- A$losses + 1 }
    w$crew[[ia]] <- A; w$crew[[ib]] <- B
    win <- if (a_won) ia else ib; los <- if (a_won) ib else ia
    news <- c(news, sprintf("%s beat %s %d-%d.", RT_CREW[[win]]$name, RT_CREW[[los]]$name, max(sc), min(sc)),
              rt_level_news(ia, A, la), rt_level_news(ib, B, lb),
              rt_tp("tp_after_game", character(0), win, los))   # Hot-headed call-outs (trainer_personalities.R)
    games <- games + 1
  }
  list(w = w, news = news, games = games)
}

# Bring the world up to now. Returns list(w, news, games, level_news, hours)
rt_advance <- function(w, now, tz) {
  slot <- RT_SLOT_MIN * 60
  start <- max(w$t %||% now, now - RT_AWAY_MAX_DAYS * 86400)
  first <- floor(start / slot) + 1; last <- floor(now / slot)
  out <- list(w = w, news = character(0), games = 0, level_news = character(0), hours = (now - (w$t %||% now)) / 3600)
  if (last >= first) {
    for (s in first:last) {
      full <- (last - s) < RT_FULL_SIM_SLOTS
      r <- rt_play_slot(w, rt_local_hour(s * slot, tz), full = full)
      w <- r$w; out$games <- out$games + r$games
      out$news <- c(out$news, r$news)
    }
  }
  w$t <- now
  out$level_news <- grep(" is now Lv | evolved into ", out$news, value = TRUE)
  w$news <- utils::tail(c(w$news, rt_short_news(out$news)), RT_NEWS_MAX)
  out$w <- w
  out
}
# Keep the board readable: every level-up and evolution, the last few results
rt_short_news <- function(news) {
  if (length(news) <= RT_NEWS_MAX) return(news)
  lv <- grep(" is now Lv | evolved into ", news)
  keep <- sort(unique(c(utils::tail(lv, RT_NEWS_MAX - 4), utils::tail(seq_along(news), 4))))
  news[keep]
}

# Your rival keeps training while you're away
rt_rival_away <- function(p, hours) {
  r <- p$rival
  if (is.null(r) || !isTRUE(r$active) || !is.finite(hours) || hours < 24) return(list(p = p, line = NULL))
  add <- min(RT_RIVAL_MAX, floor(hours / 24))
  r$bonus <- (r$bonus %||% 1) + add
  p$rival <- r
  list(p = p, line = sprintf("Your rival %s kept training while you were gone: level edge +%d.", r$name, add))
}

# ---- Coming back to a save ----------------------------------------
rt_hours_text <- function(h) if (h >= 48) sprintf("%d days", round(h / 24)) else if (h >= 1.5) sprintf("%d hours", round(h)) else "a little while"

# Called right after a save is loaded. Updates rv$player and returns a line for the welcome box (or NULL).
rt_enter <- function(rv) {
  p <- rv$player
  if (is.null(p)) return(NULL)
  fresh <- is.null(p$world)
  w <- rt_world(p)
  fake <- rt_test_opt("cl_test_away_hours")
  if (is.numeric(fake) && length(fake) == 1 && is.finite(fake) && fake > 0) w$t <- rt_now() - fake * 3600
  rv$rt_snub <- list()
  if (fresh) { p$world <- w; rv$player <- p; return("Word is a crew of trainers is out roaming the routes. They'll call you out if they spot you.") }
  r <- rt_advance(w, rt_now(), rv$tz)
  p$world <- r$w
  rr <- rt_rival_away(p, r$hours); p <- rr$p
  rv$player <- p
  if (r$hours < 1 || (r$games == 0 && is.null(rr$line))) return(NULL)
  bits <- sprintf("While you were away (%s), the roaming trainers played %d game%s.", rt_hours_text(r$hours), r$games, if (r$games == 1) "" else "s")
  lv <- utils::tail(r$level_news, 3)
  paste(c(bits, lv, if (length(r$level_news) > 3) "More on the news board at the Coach Center.", rr$line), collapse = " ")
}

# While you play: keep the world going (called about once a minute)
rt_tick <- function(rv) {
  p <- rv$player
  if (is.null(p)) return(invisible(FALSE))
  if (is.null(p$world)) { p$world <- rt_new_world(p); rv$player <- p; return(invisible(TRUE)) }   # a brand new save
  w <- p$world
  slot <- RT_SLOT_MIN * 60; now <- rt_now()
  if (floor(now / slot) <= floor((w$t %||% now) / slot)) return(invisible(FALSE))   # nothing new yet
  r <- rt_advance(w, now, rv$tz)
  p$world <- r$w
  rv$player <- p
  invisible(TRUE)
}

# ---- Where everyone is ---------------------------------------------
rt_hash <- function(...) {
  x <- sum(c(...) * c(7919, 104729, 1299709)[seq_along(c(...))]) %% 2147483646 + 1
  for (i in 1:3) x <- (x * 48271) %% 2147483647
  x / 2147483647
}
rt_spots <- function(mk, rain = FALSE) {
  M <- MAPS[[mk]]$m
  ok <- if (rain) setdiff(RT_FLOOR, RT_COURT) else RT_FLOOR
  idx <- which(matrix(M %in% ok, nrow = nrow(M)), arr.ind = TRUE)
  idx <- idx[idx[, 1] > 1 & idx[, 1] < nrow(M), , drop = FALSE]     # keep off the exits
  # not right next to a person, a door or an exit
  near <- function(i, j) {
    for (di in -1:1) for (dj in -1:1) {
      ch <- tile_at(c(i + di, j + dj), M)
      if (ch %in% c(PERSON_CHARS, DOORS, names(MAPS[[mk]]$exits))) return(TRUE)
    }
    FALSE
  }
  keep <- !vapply(seq_len(nrow(idx)), function(k) near(idx[k, 1], idx[k, 2]), logical(1))
  idx[keep, , drop = FALSE]
}
rt_spots_cache <- new.env()
rt_spots_c <- function(mk, rain) {
  key <- paste(mk, rain)
  if (is.null(rt_spots_cache[[key]])) assign(key, rt_spots(mk, rain), envir = rt_spots_cache)
  rt_spots_cache[[key]]
}

# Where each trainer is this half hour (NULL = home or asleep)
rt_plan <- function(rv) {
  if (is.null(rv$player)) return(list())
  slot <- floor(rt_now() / (RT_SLOT_MIN * 60))
  hour <- rt_hour_now(rv); rain <- rt_raining(rv)
  ids <- names(RT_CREW); out <- list(); used <- character(0)
  for (k in seq_along(ids)) {
    id <- ids[k]
    if (!rt_awake_at(id, hour)) next
    mk <- RT_MAPS[1 + floor(rt_hash(k, slot, 1) * length(RT_MAPS)) %% length(RT_MAPS)]
    sp <- rt_spots_c(mk, rain)
    if (!nrow(sp)) next
    j <- 1 + floor(rt_hash(k, slot, 2) * nrow(sp)) %% nrow(sp)
    for (tries in 0:20) {
      jj <- 1 + (j - 1 + tries * 7) %% nrow(sp)
      key <- paste(mk, sp[jj, 1], sp[jj, 2])
      if (!(key %in% used)) { used <- c(used, key); out[[id]] <- list(map = mk, pos = c(sp[jj, 1], sp[jj, 2])); break }
    }
  }
  out
}

# Live positions (they wander a step at a time while you watch)
rt_live <- function(rv) {
  slot <- floor(rt_now() / (RT_SLOT_MIN * 60))
  hr <- floor(rt_hour_now(rv))
  lv <- rv$rt_live
  if (is.null(lv) || !identical(lv$slot, slot) || !identical(lv$hour, hr) || !identical(lv$rain, rt_raining(rv))) {
    lv <- list(slot = slot, hour = hr, rain = rt_raining(rv), at = rt_plan(rv))
    rv$rt_live <- lv
  }
  lv$at
}
rt_here <- function(rv, mk = rv$map) {
  at <- rt_live(rv)
  Filter(function(a) identical(a$map, mk), at)
}
rt_who_at <- function(rv, pos) {
  h <- rt_here(rv)
  for (id in names(h)) if (all(h[[id]]$pos == pos)) return(id)
  NULL
}

# One wandering step for everyone on your map
rt_wander <- function(rv) {
  if (rv$stage != "town" || !is.null(rv$dlg_action) || !(rv$map %in% RT_MAPS)) return(invisible())
  lv <- isolate(rv$rt_live); if (is.null(lv)) return(invisible())
  at <- lv$at; M <- MAPS[[rv$map]]$m
  ok <- rt_spots_c(rv$map, isTRUE(lv$rain))
  okk <- paste(ok[, 1], ok[, 2])
  moved <- FALSE
  for (id in names(at)) {
    if (!identical(at[[id]]$map, rv$map) || runif(1) < 0.45) next
    d <- list(c(-1, 0), c(1, 0), c(0, -1), c(0, 1))[[sample.int(4, 1)]]
    np <- at[[id]]$pos + d
    if (!(paste(np[1], np[2]) %in% okk)) next
    if (all(np == rv$pos)) next
    if (any(vapply(at, function(a) identical(a$map, rv$map) && all(a$pos == np), logical(1)))) next
    at[[id]]$pos <- np; moved <- TRUE
  }
  if (moved) { lv$at <- at; rv$rt_live <- lv }
  invisible()
}

# ---- Challenges --------------------------------------------------
rt_cooling <- function(rv, id) {
  now <- rt_now()
  last <- rv$player$world$crew[[id]]$last_vs %||% 0
  snub <- rv$rt_snub[[id]] %||% 0
  now - max(last, snub) < rt_tp("tp_cooldown_min", RT_COOLDOWN_MIN, id, RT_COOLDOWN_MIN) * 60   # (trainer_personalities.R)
}
# Played them today (win, loss or HORSE)? Then they don't call you out on a walk-by
# until the next day; talk to them for a rematch (played_today.R).
rt_played_today <- function(rv, id) {
  if (!exists("pd_quiet", mode = "function")) return(FALSE)
  isTRUE(tryCatch(pd_quiet(rv, paste0("rt:", id), at = rv$player$world$crew[[id]]$last_vs),
                  error = function(e) FALSE))
}
rt_creature_now <- function(rv, id) rt_creature(id, rt_world(rv$player)$crew[[id]])

rt_challenge <- function(rv, id, say) {
  m <- RT_CREW[[id]]; cr <- rt_world(rv$player)$crew[[id]]
  cpu <- rt_creature(id, cr)
  rec <- if ((cr$vs_w + cr$vs_l) > 0) sprintf(" You're %d-%d against me.", cr$vs_l, cr$vs_w) else ""
  rv$rt_pending <- id
  hi <- rt_tp("tp_hi", m$hi, id, cr, m$hi)   # Hot-headed ones talk trash (trainer_personalities.R)
  say(sprintf("%s: %s My %s is Lv %d.%s First to 11?", m$name, hi, cpu$name, cr$level, rec), "roam")
}

# You walked into a roaming trainer, or pressed A next to one. TRUE if someone was there.
rt_talk_at <- function(rv, pos, say) {
  if (is.null(rv$player) || !(rv$map %in% RT_MAPS)) return(FALSE)
  id <- rt_who_at(rv, pos)
  if (is.null(id)) return(FALSE)
  rt_challenge(rv, id, say)   # you walked up to them, so they'll always run it back with you
  TRUE
}

# After each step: does anyone see you?
rt_spot <- function(rv, say) {
  if (is.null(rv$player) || !is.null(rv$dlg_action) || !(rv$map %in% RT_MAPS)) return(FALSE)
  h <- rt_here(rv); M <- MAPS[[rv$map]]$m
  for (id in names(h)) {
    if (rt_cooling(rv, id) || rt_played_today(rv, id)) next   # played today: they wait for tomorrow (played_today.R)
    tp <- h[[id]]$pos; d <- rv$pos - tp
    if (!(d[1] == 0 || d[2] == 0) || max(abs(d)) > rt_tp("tp_sight", RT_SIGHT, id, RT_SIGHT) || max(abs(d)) == 0) next   # (trainer_personalities.R)
    step <- sign(d); cell <- tp; clear <- TRUE
    while (!all(cell + step == rv$pos)) {
      cell <- cell + step
      if (!(tile_at(cell, M) %in% WALKABLE)) { clear <- FALSE; break }
    }
    if (!clear) next
    rt_challenge(rv, id, say)
    return(TRUE)
  }
  FALSE
}

# Yes / Not now
rt_go <- function(rv, start_battle) {
  id <- rv$rt_pending; rv$rt_pending <- NULL
  if (is.null(id) || is.null(RT_CREW[[id]])) return(invisible())
  rv$rt_fight <- id
  start_battle(RT_CREW[[id]]$name)
}
rt_not_now <- function(rv) {
  id <- rv$rt_pending; rv$rt_pending <- NULL
  if (is.null(id)) return(invisible())
  s <- rv$rt_snub %||% list(); s[[id]] <- rt_now(); rv$rt_snub <- s
  rt_tp("tp_ducked", NULL, rv, id)   # a Hot-headed one tells the board (trainer_personalities.R)
}

# The opponent for a roaming trainer's game (start_battle hook)
rt_cpu <- function(rv, cpu, trainer) {
  id <- rv$rt_fight
  if (is.null(id) || !identical(RT_CREW[[id]]$name, trainer)) { rv$rt_fight <- NULL; return(cpu) }
  rt_creature_now(rv, id)
}

# After the game (end_battle hook). Returns list(p, lines)
rt_after <- function(rv, p, won) {
  id <- rv$rt_fight
  if (is.null(id)) return(list(p = p, lines = character(0)))
  rv$rt_fight <- NULL
  w <- rt_world(p); cr <- w$crew[[id]]; old <- cr$level
  cr <- rt_gain(cr, !won, p$level)
  if (won) { cr$losses <- cr$losses + 1; cr$vs_l <- cr$vs_l + 1 } else { cr$wins <- cr$wins + 1; cr$vs_w <- cr$vs_w + 1 }
  cr$last_vs <- rt_now()
  w$crew[[id]] <- cr
  m <- RT_CREW[[id]]
  lv <- rt_level_news(id, cr, old)
  w$news <- utils::tail(c(w$news, sprintf("%s %s %s.", p$name, if (won) "beat" else "lost to", m$name), lv), RT_NEWS_MAX)
  p$world <- w
  lines <- c(sprintf("%s: %s", m$name, if (won) "Good run. I'm going back out to train, see you on the road."
                                       else "That's what the road teaches you. Run it back in a bit."),
             if (length(lv)) lv)
  list(p = p, lines = lines)
}

# ---- Drawing them on the map ------------------------------------------
rt_map_svg <- function(svg, mk, rv) {
  if (is.null(rv$player) || !(mk %in% RT_MAPS)) return(svg)
  h <- rt_here(rv, mk)
  if (!length(h)) return(svg)
  bits <- character(0)
  for (id in names(h)) {
    pos <- h[[id]]$pos; m <- RT_CREW[[id]]
    cx <- (pos[2] - 0.5) * TS; cy <- (pos[1] - 0.5) * TS
    bits <- c(bits, sprintf(paste0('<g shape-rendering="auto"><circle cx="%g" cy="%g" r="6" fill="#5b3a29"/>',
                                   '<rect x="%g" y="%g" width="14" height="13" rx="3" fill="%s"/>',
                                   '<rect x="%g" y="%g" width="5" height="9" rx="1.5" fill="#6b4a2b"/></g>'),
                            cx, cy - 6, cx - 7, cy, m$jersey, cx + 5, cy + 1))   # a little backpack: they're out roaming
    if (!rt_cooling(rv, id) && !rt_played_today(rv, id))
      bits <- c(bits, sprintf(paste0('<g shape-rendering="auto"><circle cx="%g" cy="%g" r="5.5" fill="#ffd166" stroke="#14161c" stroke-width="1"/>',
                                     '<rect x="%g" y="%g" width="1.8" height="4.5" fill="#14161c"/><rect x="%g" y="%g" width="1.8" height="1.6" fill="#14161c"/></g>'),
                              cx + 8, cy - 14, cx + 7.1, cy - 17.5, cx + 7.1, cy - 12.2))   # "!": ready to play you
  }
  sub("</svg>$", paste0(paste(bits, collapse = ""), "</svg>"), svg)
}

# ---- The news board (Coach Center) ------------------------------------
rt_card <- function(rv) {
  p <- rv$player
  if (is.null(p)) return(NULL)
  w <- rt_world(p)
  at <- rt_live(rv)
  rows <- lapply(names(RT_CREW), function(id) {
    m <- RT_CREW[[id]]; cr <- w$crew[[id]]
    where <- if (!is.null(at[[id]])) paste("now in", MAPS[[at[[id]]$map]]$name)
             else if (rt_night_kind(m$kind)) "asleep, comes out at night" else "home for the night"
    div(class = "stats", sprintf("%s%s: %s Lv %d, %d-%d, %s", m$name, rt_tp("tp_tag", "", id, cr), rt_creature(id, cr)$name, cr$level,
                                 cr$wins, cr$losses, where))
  })
  news <- rev(utils::tail(w$news, 6))
  div(class = "card", style = "border-color:#ffd166",
      div(class = "who", "Roaming trainers"),
      h3("Out on the road"),
      rows,
      div(class = "who", style = "margin-top:6px", "World news"),
      if (length(news)) lapply(news, function(x) div(class = "stats", x))
      else div(class = "stats", "Nothing yet. They play each other every half hour while they're awake."))
}

# ---- Server bits ----------------------------------------------------
rt_server <- function(input, output, rv) {
  output$rt_card <- renderUI(rt_card(rv))
  # The world keeps going while you play: games every half hour
  observe({
    invalidateLater(60000)
    if (isolate(rv$stage) %in% c("town", "hub")) isolate(tryCatch(rt_tick(rv), error = function(e) NULL))
  })
  # They wander a step at a time while you watch
  observe({
    invalidateLater(RT_STEP_SEC * 1000)
    isolate(tryCatch(rt_wander(rv), error = function(e) NULL))
  })
}

# ---- Trainer personalities (trainer_personalities.R) -----------------
# Grinder, Lazy, Hot-headed. Loaded last so it can use the helpers above.
TP_ON <- exists("load_module", mode = "function") && load_module("trainer_personalities.R") && exists("tp_of")
