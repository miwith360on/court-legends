# ============================================================
# Court Legends  -  Live win chance bar (its own module)
#
# A meter across the top of every battle (1v1 and 2v2, Game Boy and classic
# looks) that shows each side's chance to win and swings after every
# possession.
#
# How the number is made (only from things you can see on the screen):
#   - the score, the target, each creature's stamina, level and stats, and
#     the matchup (types, court, crowd, specialties: whatever the real rules
#     would apply)
#   - a few short "what if" runs: the next few possessions are played out
#     with the real battle rules (resolve_possession and every module that
#     wraps it), both sides picking the way the game's own CPU picks
#   - the rest of the game is worked out exactly from how often each side
#     scored in those runs (a small table, no guessing loop)
#
# What it never does:
#   - it never looks at the move the CPU is about to pick
#   - it never changes a roll: the game's dice are put back exactly as they
#     were, so the next real possession plays out the same as without the bar
#   - it never writes anything: the "what if" runs play in a scratch copy, so
#     trophies, the mixtape, crowd noise and the save never see them
#   - the AI never reads it (nothing in the game's brain calls it)
#
# If this file is missing or breaks, battles play exactly as before, with
# no bar.
# ============================================================

WP_CHAINS  <- 60   # "what if" runs per update (Claude's pick)
WP_HORIZON <- 3    # possessions played out in each run before the table takes over (Claude's pick)
# The usual rhythm of a matchup: 16 practice games when the battle starts,
# 2 more after every possession (sharper as the game goes), up to 40 games
# (Claude's picks)
WP_RHYTHM  <- 16
WP_RHYTHM_ADD <- 2
WP_RHYTHM_MAX <- 40
WP_RHYTHM_DUO <- 8   # 2v2 games run to 21, so half as many to start (Claude's pick)
WP_SHOW_MIN <- 1   # the bar never shows 0% or 100% until the game is over
WP_SHOW_MAX <- 99

`%||%` <- get0("%||%", ifnotfound = function(a, b) if (is.null(a)) b else a)

# ---- A scratch copy of this game's session notes -----------------------------
# Modules read the court, the crowd, the Warehouse lights and so on from the
# session, so the runs need them. Writes go to the copy and are thrown away.
wp_scratch_domain <- function() {
  real <- shiny::getDefaultReactiveDomain()
  fake <- new.env()
  fake$userData <- new.env()
  ud <- tryCatch(real$userData, error = function(e) NULL)
  if (is.environment(ud))
    for (k in ls(ud, all.names = TRUE)) assign(k, get(k, envir = ud), envir = fake$userData)
  fake
}

# Run expr with its own dice, then put the game's dice back as they were
wp_with_dice <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit({
    if (had) assign(".Random.seed", old, envir = globalenv())
    else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv())
  }, add = TRUE)
  set.seed(seed)
  expr
}

# The same position always gives the same number (no flicker on a redraw)
wp_seed <- function(key) {
  v <- utf8ToInt(key)
  as.integer(sum((v * seq_along(v)) %% 7919 * 131) %% 2147483647) + 1L
}

# ---- One possession with the real rules, both sides picking like the CPU ----
# o: the creature with the ball, d: its guard. my/opp are the team scores.
wp_possession <- function(o, d, my, opp, target) {
  om <- as.character(cpu_pick(o, d, list(my = my, opp = opp, target = target)))
  dm <- cpu_def_pick(d, list(my = opp, opp = my, target = target, player = o))   # player: who has the ball in this run
  dm <- as.character(ds_call("ds_cpu_def", dm, d, dm))
  r  <- resolve_possession(o, d, om, dm)
  a  <- r$att
  b  <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
  if (identical(om, "Sig")) a$sig_used <- TRUE
  list(o = a, d = b, pts = (a$points %||% 0) - (o$points %||% 0), keep = isTRUE(r$oreb))
}

# ---- How each side usually does over a game ---------------------------------
# Whole practice games from 0-0 and fresh legs, with the real rules and both
# sides picking like the CPU (resting, end-of-game pressure and all). This is
# what the table uses past the first few trips, so a tired creature isn't
# treated as tired forever. sides: list of two teams (1v1: one creature a team).

wp_rhythm <- function(sides, target, runs = WP_RHYTHM, cap = 200) {
  blank <- function() list(pts = numeric(0), keep = logical(0))
  out <- list(blank(), blank())
  tp <- function(x) sum(vapply(x, function(c) as.numeric(c$points %||% 0), 0))
  fresh <- lapply(sides, function(team) lapply(team, function(cr) {
    cr$points <- 0; cr$stamina <- cr$max_stamina %||% cr$stamina; cr$sig_used <- FALSE; cr$chill <- NULL
    cr$of_streak <- 0; cr
  }))
  for (run in seq_len(runs)) {
    t <- fresh; o <- if (run %% 2) 1L else 2L
    out$runs <- (out$runs %||% 0) + 1
    for (n in seq_len(cap)) {
      d <- 3L - o
      i <- if (length(t[[o]]) > 1) sample.int(length(t[[o]]), 1) else 1L
      j <- min(i, length(t[[d]]))
      my <- tp(t[[o]]); opp <- tp(t[[d]])
      r <- wp_possession(t[[o]][[i]], t[[d]][[j]], my, opp, target)
      t[[o]][[i]] <- r$o; t[[d]][[j]] <- r$d
      out[[o]]$pts  <- c(out[[o]]$pts, r$pts)
      out[[o]]$keep <- c(out[[o]]$keep, r$keep)
      if (tp(t[[o]]) >= target) break
      if (!r$keep) o <- d
    }
  }
  out
}

# The rhythm for this matchup, with its own dice (add_to: grow an older one)
wp_rhythm_for <- function(sides, target, seed, runs = WP_RHYTHM, add_to = NULL) {
  new <- wp_with_dice(seed, shiny::withReactiveDomain(wp_scratch_domain(), wp_rhythm(sides, target, runs = runs)))
  if (is.null(add_to)) return(new)
  for (i in 1:2) for (f in c("pts", "keep")) add_to[[i]][[f]] <- c(add_to[[i]][[f]], new[[i]][[f]])
  add_to$runs <- (add_to$runs %||% 0) + (new$runs %||% 0)
  add_to
}

# ---- The rest of the game, worked out exactly --------------------------------
# outA / outB: each side's trips from the rhythm (points, kept the ball).
# Returns V[a + 1, b + 1, ball]: side A's chance to win from a-b, ball 1 = A, 2 = B.
wp_table <- function(outA, outB, target) {
  T <- target
  V <- array(NA_real_, c(T, T, 2))
  get <- function(a, b, ball) if (a >= T) 1 else if (b >= T) 0 else V[a + 1, b + 1, ball]
  sumup <- function(pts, keep) {
    n <- length(pts)
    list(n = n, pts = pts, keep = keep,
         p0keep = sum(pts == 0 & keep) / n, p0lose = sum(pts == 0 & !keep) / n)
  }
  if (!length(outA$pts) || !length(outB$pts)) return(NULL)
  A <- sumup(outA$pts, outA$keep); B <- sumup(outB$pts, outB$keep)
  for (s in (2 * T - 2):0) {
    for (a in max(0, s - (T - 1)):min(T - 1, s)) {
      b <- s - a
      cA <- 0
      for (k in which(A$pts > 0)) cA <- cA + get(a + A$pts[k], b, if (A$keep[k]) 1 else 2)
      cA <- cA / A$n
      cB <- 0
      for (k in which(B$pts > 0)) cB <- cB + get(a, b + B$pts[k], if (B$keep[k]) 2 else 1)
      cB <- cB / B$n
      if (A$p0keep >= 1 || B$p0keep >= 1) { V[a + 1, b + 1, ] <- 0.5; next }
      c1 <- cA / (1 - A$p0keep); u <- A$p0lose / (1 - A$p0keep)
      c2 <- cB / (1 - B$p0keep); v <- B$p0lose / (1 - B$p0keep)
      den <- 1 - u * v
      if (den <= 1e-9) { V[a + 1, b + 1, ] <- 0.5; next }
      x <- (c1 + u * c2) / den
      V[a + 1, b + 1, 1] <- x
      V[a + 1, b + 1, 2] <- c2 + v * x
    }
  }
  V
}

# ---- 1v1 ------------------------------------------------------------------------
# Your chance to win (0 to 1). ball: "you" or "them".
wp_chance_1v1 <- function(you, them, target, ball = "you",
                          chains = WP_CHAINS, horizon = WP_HORIZON, seed = 1L, rhythm = NULL) {
  sides <- list(you, them)
  for (i in 1:2) sides[[i]]$points <- sides[[i]]$points %||% 0
  ends <- vector("list", chains)
  wp_with_dice(seed, shiny::withReactiveDomain(wp_scratch_domain(), {
    if (is.null(rhythm)) rhythm <- wp_rhythm(list(list(sides[[1]]), list(sides[[2]])), target)
    for (ch in seq_len(chains)) {
      s <- sides; o <- if (identical(ball, "them")) 2L else 1L
      done <- 0L
      for (n in seq_len(horizon)) {
        d <- 3L - o
        r <- wp_possession(s[[o]], s[[d]], s[[o]]$points, s[[d]]$points, target)
        s[[o]] <- r$o; s[[d]] <- r$d
        if (s[[o]]$points >= target) { done <- o; break }
        if (!r$keep) o <- d
      }
      ends[[ch]] <- list(a = s[[1]]$points, b = s[[2]]$points, ball = o, done = done)
    }
  }))
  wp_finish(ends, rhythm, target)
}

# Average the runs' end spots through the table
wp_finish <- function(ends, out, target) {
  V <- wp_table(out[[1]], out[[2]], target)
  vals <- vapply(ends, function(e) {
    if (e$done == 1L) return(1)
    if (e$done == 2L) return(0)
    if (is.null(V)) return(0.5)
    V[min(e$a, target - 1) + 1, min(e$b, target - 1) + 1, e$ball]
  }, 0)
  mean(vals)
}

# ---- 2v2 ------------------------------------------------------------------------
# Each slot guards the same slot on the other team. sel: who has your ball
# now; shooter: who has theirs (both shown on the screen). After that, the
# ball handler is a coin flip each trip.
wp_chance_2v2 <- function(tm, cp, target, ball = "you", sel = 1L, shooter = 1L,
                          chains = WP_CHAINS, horizon = WP_HORIZON, seed = 1L, rhythm = NULL) {
  tp <- function(x) sum(vapply(x, function(c) as.numeric(c$points %||% 0), 0))
  teams <- list(tm, cp)
  ends <- vector("list", chains)
  wp_with_dice(seed, shiny::withReactiveDomain(wp_scratch_domain(), {
    if (is.null(rhythm)) rhythm <- wp_rhythm(teams, target)
    for (ch in seq_len(chains)) {
      t <- teams; o <- if (identical(ball, "them")) 2L else 1L
      first <- TRUE; done <- 0L
      for (n in seq_len(horizon)) {
        d <- 3L - o
        i <- if (first) as.integer(if (o == 1L) sel else shooter) else sample.int(2, 1)
        if (is.na(i) || !(i %in% 1:2)) i <- 1L
        first <- FALSE
        r <- wp_possession(t[[o]][[i]], t[[d]][[i]], tp(t[[o]]), tp(t[[d]]), target)
        t[[o]][[i]] <- r$o; t[[d]][[i]] <- r$d
        if (tp(t[[o]]) >= target) { done <- o; break }
        if (!r$keep) o <- d
      }
      ends[[ch]] <- list(a = tp(t[[1]]), b = tp(t[[2]]), ball = o, done = done)
    }
  }))
  wp_finish(ends, rhythm, target)
}

# ---- The look ---------------------------------------------------------------------
wp_pct <- function(x) as.integer(round(100 * x))

# pct: your chance (0 to 100). from: where the bar was before this play.
# note: a short line under the bar (or NULL). them: their label.
wp_classic_ui <- function(pct, from, them, note = NULL) {
  div(class = "wp", role = "meter", `aria-valuemin` = 0, `aria-valuemax` = 100, `aria-valuenow` = pct,
      `aria-label` = sprintf("Win chance: you %d percent, %s %d percent", pct, them, 100 - pct),
      title = "Worked out from the score, stamina and matchup. It never changes a roll.",
      div(class = "wp-head",
          span(class = "wp-you", sprintf("YOU %d%%", pct)),
          span(class = "wp-title", "WIN CHANCE"),
          span(class = "wp-them", sprintf("%d%% %s", 100 - pct, toupper(them)))),
      div(class = "wp-track",
          div(class = "wp-fill", style = sprintf("width:%d%%; --wp-from:%d%%;", pct, from)),
          div(class = "wp-mid")),
      if (length(note)) div(class = "wp-note", note))
}

wp_gb_ui <- function(pct, from, them, note = NULL) {
  div(class = "gb-screen wp-gb", role = "meter", `aria-valuemin` = 0, `aria-valuemax` = 100, `aria-valuenow` = pct,
      `aria-label` = sprintf("Win chance: you %d percent, %s %d percent", pct, them, 100 - pct),
      title = "Worked out from the score, stamina and matchup. It never changes a roll.",
      div(class = "wp-gb-head",
          span(sprintf("YOU %d%%", pct)),
          span(class = "wp-gb-title", "WIN"),
          span(sprintf("%d%% %s", 100 - pct, toupper(them)))),
      div(class = "wp-gb-track",
          div(class = "wp-gb-fill", style = sprintf("width:%d%%; --wp-from:%d%%;", pct, from)),
          div(class = "wp-gb-mid")),
      if (length(note)) div(class = "wp-gb-note", toupper(note)))
}

WP_CSS <- "
.wp { background: #1f232b; border: 2px solid #2d333e; border-radius: 12px; padding: 8px 12px 9px; margin-bottom: 10px; }
.wp-head { display: flex; justify-content: space-between; align-items: baseline; gap: 8px;
  font-weight: 800; font-size: 13px; margin-bottom: 6px; }
.wp-you { color: #f28c28; } .wp-them { color: #9d97ea; text-align: right; }
.wp-title { color: #8a93a3; font-size: 11px; letter-spacing: 2px; }
.wp-track { position: relative; height: 14px; border-radius: 7px; background: #9d97ea; overflow: hidden; }
.wp-fill { position: absolute; left: 0; top: 0; bottom: 0; background: #f28c28;
  border-right: 2px solid #14161c; animation: wp-slide 0.7s ease-out both; }
.wp-mid { position: absolute; left: 50%; top: -2px; bottom: -2px; width: 2px; margin-left: -1px;
  background: rgba(20, 22, 28, 0.55); }
.wp-note { color: #c8cdd6; font-size: 12px; margin-top: 5px; text-align: center; }
@keyframes wp-slide { from { width: var(--wp-from); } }

.wp-slot-gb { max-width: 420px; margin: 0 auto; }
.gb-screen.wp-gb { margin: 0 auto; padding: 10px 12px 4px; border-radius: 10px 10px 0 0; }
.wp-slot-gb:has(.wp-gb) + .gb-screen { border-radius: 0 0 10px 10px; padding-top: 6px; }
.wp-gb-head { display: flex; justify-content: space-between; gap: 8px; color: var(--gb3);
  font-size: 8px; line-height: 12px; letter-spacing: 1px; margin-bottom: 5px; }
.wp-gb-head span:last-child { text-align: right; min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.wp-gb-title { color: var(--gb2); }
.wp-gb-track { position: relative; height: 12px; background: var(--gb1); border: 2px solid var(--gb3); }
.wp-gb-fill { position: absolute; left: 0; top: 0; bottom: 0; background: var(--gb3);
  background-image: repeating-linear-gradient(90deg, var(--gb3) 0 6px, var(--gb2) 6px 8px);
  animation: wp-gb-slide 0.7s steps(6, end) both; }
.wp-gb-mid { position: absolute; left: 50%; top: -5px; bottom: -5px; width: 2px; margin-left: -1px; background: var(--gb0);
  box-shadow: 0 0 0 1px var(--gb2); }
.wp-gb-note { color: var(--gb2); font-size: 7px; line-height: 11px; letter-spacing: 1px; margin-top: 5px; text-align: center; }
@keyframes wp-gb-slide { from { width: var(--wp-from); } }
@media (prefers-reduced-motion: reduce) { .wp-fill, .wp-gb-fill { animation: none; } }
"

# The line under the bar
wp_note <- function(hist, pct, winner) {
  if (!is.null(winner)) {
    low <- min(hist, 100L); high <- max(hist, 0L)
    if (identical(winner, "player") && low <= 30) return(sprintf("Comeback from %d%%!", low))
    if (!identical(winner, "player") && high >= 70) return(sprintf("You were up to %d%%.", high))
    return(if (identical(winner, "player")) "Final: you win." else "Final.")
  }
  if (!length(hist)) return(NULL)
  sw <- pct - tail(hist, 1)
  if (abs(sw) < 1) return(NULL)
  sprintf("%s%d on that play", if (sw > 0) "+" else "", sw)
}

# ---- Server side --------------------------------------------------------------------
# team_pts and duo_target come from the 2v2 code in app.R's server
wp_server <- function(input, output, rv, team_pts = NULL, duo_target = 21) {
  memo <- new.env()
  memo$hist <- integer(0); memo$key <- ""; memo$pct <- 50L; memo$battle <- ""; memo$rkey <- ""

  # the matchup itself (what the usual rhythm depends on)
  mu <- function(cr) paste(cr$name, cr$level, cr$shooting, cr$speed, cr$defense, cr$max_stamina,
                           cr$persona %||% "", sep = "/")
  sig <- function(cr) paste(cr$name, cr$level, round(cr$stamina %||% 0), cr$points %||% 0,
                            isTRUE(cr$sig_used), cr$of_streak %||% 0, cr$ds_cool %||% 0, sep = "/")

  output$wp_bar <- renderUI({
    st <- rv$stage
    if (!(st %in% c("battle", "duo"))) return(NULL)
    gb <- isTRUE(get0("GB_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(gb_on(rv), error = function(e) FALSE))
    winner <- rv$winner
    ball <- if (identical(rv$phase, "offense")) "you" else "them"
    if (st == "battle") {
      req(rv$player, rv$cpu)
      p <- rv$player; cpu <- rv$cpu; target <- rv$target %||% 11
      mine <- p$points %||% 0; theirs <- cpu$points %||% 0
      them <- cpu$name %||% "CPU"
      key <- paste("1v1", target, ball, sig(p), sig(cpu), sep = "|")
      rkey <- paste("1v1", target, mu(p), mu(cpu), sep = "|")
    } else {
      req(length(rv$team) == 2, length(rv$cpus) == 2)
      tm <- rv$team; cp <- rv$cpus; target <- duo_target
      tp <- function(x) sum(vapply(x, function(c) as.numeric(c$points %||% 0), 0))
      mine <- tp(tm); theirs <- tp(cp)
      them <- "THEM"
      key <- paste("2v2", target, ball, rv$duo_sel %||% 1, rv$duo_cpu_shooter %||% 1,
                   paste(vapply(c(tm, cp), sig, ""), collapse = "|"), sep = "|")
      rkey <- paste("2v2", target, paste(vapply(c(tm, cp), mu, ""), collapse = "|"), sep = "|")
    }
    # A new battle: nobody has played a possession and it's 0-0
    fresh <- !length(rv$read_off) && !length(rv$read_def) && mine == 0 && theirs == 0
    bid <- paste(st, rv$opponent %||% "", if (st == "battle") rv$cpu$name else "", sep = "|")
    if (fresh && (!identical(memo$battle, bid) || length(memo$hist))) {
      memo$hist <- integer(0); memo$battle <- bid; memo$key <- ""
    }

    if (!is.null(winner)) {
      pct <- if (identical(winner, "player")) 100L else 0L
    } else if (identical(key, memo$key)) {
      pct <- memo$pct
    } else {
      ch <- tryCatch({
        sides <- if (st == "battle") list(list(p), list(cpu)) else list(tm, cp)
        if (!identical(memo$rkey, rkey)) {
          memo$rhythm <- wp_rhythm_for(sides, target, wp_seed(rkey),
                                       runs = if (st == "battle") WP_RHYTHM else WP_RHYTHM_DUO)
          memo$rkey <- rkey
        } else if ((memo$rhythm$runs %||% 0) < WP_RHYTHM_MAX) {
          memo$rhythm <- wp_rhythm_for(sides, target, wp_seed(paste(rkey, memo$rhythm$runs)),
                                       runs = WP_RHYTHM_ADD, add_to = memo$rhythm)
        }
        if (st == "battle") wp_chance_1v1(p, cpu, target, ball, seed = wp_seed(key), rhythm = memo$rhythm)
        else wp_chance_2v2(tm, cp, target, ball, sel = rv$duo_sel %||% 1,
                           shooter = rv$duo_cpu_shooter %||% 1, seed = wp_seed(key), rhythm = memo$rhythm)
      }, error = function(e) NULL)
      if (is.null(ch) || is.na(ch)) return(NULL)
      pct <- max(WP_SHOW_MIN, min(WP_SHOW_MAX, wp_pct(ch)))
    }

    if (is.null(winner) && !identical(key, memo$key)) {
      # a new spot: the old one goes into the history (a redraw of the same spot doesn't)
      if (nzchar(memo$key)) memo$hist <- c(memo$hist, memo$pct)
      memo$key <- key; memo$pct <- pct
    }
    if (!is.null(winner)) {
      seen <- c(memo$hist, memo$pct)
      from <- memo$pct
    } else {
      seen <- memo$hist
      from <- if (length(seen)) tail(seen, 1) else pct   # first look: no slide
    }
    note <- wp_note(seen, pct, winner)
    ui <- if (gb) wp_gb_ui(pct, from, them, note) else wp_classic_ui(pct, from, them, note)
    tagList(tags$style(HTML(WP_CSS)), ui)
  })
}

# Where the bar goes on each battle screen (app.R puts this first)
wp_slot <- function(gb = FALSE) uiOutput("wp_bar", class = if (gb) "wp-slot-gb" else "wp-slot")
