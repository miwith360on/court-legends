# ============================================================
# Court Legends  -  Balance simulator
#
# Run this on your laptop, never on shinyapps.io. From the game folder:
#   Rscript balance_simulator/balance_sim.R            (full run, about 65,000 games, 15 to 25 minutes)
#   Rscript balance_simulator/balance_sim.R quick      (small test run, a minute or two)
# or in RStudio: setwd() to the game folder and source("balance_simulator/balance_sim.R").
#
# What it does
#   1. Loads the real game rules from app.R and every module, the way the live
#      game does (resolve_possession, stamina, types, On Fire, and-ones, game
#      plans, weight room, evolutions, new creatures...). Nothing is copied, so
#      when a number changes in the game, the next run plays by the new number.
#   2. Creature league: every creature plays every other creature at Lv 5,
#      Lv 15 (first evolution) and Lv 30 (final form). Both sides are built by
#      make_cpu() at the same level and both play with the game's own CPU
#      brain (cpu_pick and cpu_def_pick). Same limits for both sides.
#   3. Move lab: every offense move (Jumper, Three, Drive, the 5 learned moves
#      and every signature move) against every defense (Contest, Block, Steal,
#      Rest and the 5 defense specialties), one possession at a time.
#   4. One-move test: a creature that only ever uses one move (rests when it
#      can't pay) against the normal CPU with the same creature at the same
#      level. If spamming one move beats the smart CPU, that move is too good.
#      Same test for defense: only ever Contest, Block, Steal or a specialty.
#   5. What-if: for each creature it flags, it tries that creature again with
#      its top stat 5 and 10 lower, so you can see what a tweak would do.
#      This only changes the copy inside the simulator, never the game.
#   6. Writes a plain-text report, CSV tables and charts to
#      balance_simulator/results/ (or the folder in Sys.setenv(BS_OUT = ...)).
#
# It never changes a number in the game. It only reports. The flag lines
# (BS_FLAG below) are starting points you can change.
# ============================================================

`%||%` <- function(a, b) if (is.null(a)) b else a
args  <- commandArgs(trailingOnly = TRUE)
QUICK <- "quick" %in% args || identical(Sys.getenv("BS_QUICK"), "1")

BS_LEVELS     <- c(5, 15, 30)                     # before evolving, first form, final form
BS_GAMES      <- if (QUICK) 6 else 100            # games per creature pair per level
BS_TRIALS     <- if (QUICK) 150 else 1000         # possessions per move / defense pair
BS_SPAM_GAMES <- if (QUICK) 6 else 150            # games per creature for the one-move test
BS_WHATIF     <- if (QUICK) 4 else 20             # games per pair in the what-if test
BS_TARGET     <- 11                               # first to 11, like a normal 1v1
BS_CAP        <- 300                              # possessions before a game is called a draw
BS_SEED       <- 2027
BS_FLAG <- list(
  creature_strong = 0.58,   # overall win rate at or above this: too strong
  creature_weak   = 0.42,   # at or below this: too weak (listed, not "too strong")
  level_strong    = 0.65,   # at any one level
  matchup         = 0.85,   # one creature beats another this often: one-sided matchup
  spam            = 0.58,   # spamming one move or defense wins this often vs the smart CPU
  move_edge       = 0.15    # a move's points per try beat the best basic move by this much
)
BS_CORES <- if (.Platform$OS.type == "windows") 1L else max(1L, min(8L, parallel::detectCores() - 0L))

stopifnot(file.exists("app.R"))
OUT_DIR <- Sys.getenv("BS_OUT", file.path("balance_simulator", "results"))
dir.create(OUT_DIR, showWarnings = FALSE, recursive = TRUE)
RNGkind("L'Ecuyer-CMRG"); set.seed(BS_SEED)
t_start <- Sys.time()

# ---- 1. Load the real game -------------------------------------------------
# Every top-level line of app.R except the final shinyApp() call, so the
# modules load and wrap the battle functions exactly like the live game.
game <- new.env()
suppressMessages(suppressWarnings({
  for (e in parse("app.R", keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1]], as.name("shinyApp"))) next
    tryCatch(eval(e, game), error = function(err) message("Skipped a line of app.R: ", conditionMessage(err)))
  }
}))
in_game <- function(f) { environment(f) <- game; f }
# Same, but keeps the values the function was made with (for the one-move pickers)
with_game <- function(f, ...) { e <- list2env(list(...), parent = game); environment(f) <- e; f }
KINDS <- names(game$species)
mods_on <- local({ n <- grep("_ON$", ls(game), value = TRUE); sub("_ON$", "", n[vapply(n, function(x) isTRUE(get(x, game)), TRUE)]) })
cat(sprintf("Loaded the game: %d creatures (%s)\nModules on: %s\n", length(KINDS), paste(KINDS, collapse = ", "),
            paste(mods_on, collapse = " ")))

# ---- 2. A 1v1 game, possession by possession ---------------------------------
# A "picker" is function(me, opp, role, ctx) -> move name. The loop is the same
# one the live game runs in its battle screen (app.R, "Your ball" / "Their ball").
new_side <- in_game(function(level, kind, tweak = NULL) {
  cr <- make_cpu(level, kind = kind)
  if (!is.null(tweak)) cr[[tweak$stat]] <- cr[[tweak$stat]] + tweak$by
  cr$points <- 0; cr$stamina <- cr$max_stamina; cr$sig_used <- FALSE; cr$of_streak <- 0; cr$of_mark <- 0
  cr$ds_cool <- 0; cr$chill <- NULL
  cr
})

play_game <- in_game(function(s1, s2, pick1, pick2, target = 11, cap = 300) {
  s <- list(s1, s2); pick <- list(pick1, pick2)
  read_off <- list(list(), list()); read_def <- list(list(), list())
  tally <- list(list(), list())
  ball <- sample(1:2, 1)
  for (n in seq_len(cap)) {
    o <- ball; d <- 3 - ball
    ctx_o <- list(my = s[[o]]$points, opp = s[[d]]$points, target = target, read = read_def[[d]])
    ctx_d <- list(my = s[[d]]$points, opp = s[[o]]$points, target = target, read = read_off[[o]])
    om <- as.character(pick[[o]](s[[o]], s[[d]], "off", ctx_o))
    dm <- as.character(pick[[d]](s[[d]], s[[o]], "def", ctx_d))
    rk_o <- lo_call("lo_like", om, om); rk_d <- ds_call("ds_spec", NULL, dm)$base %||% dm
    read_off[[o]][[rk_o]] <- (read_off[[o]][[rk_o]] %||% 0) + 1
    read_def[[d]][[rk_d]] <- (read_def[[d]][[rk_d]] %||% 0) + 1
    before <- s[[o]]$points
    r <- resolve_possession(s[[o]], s[[d]], om, dm)
    s[[o]] <- r$att
    s[[d]] <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
    if (om == "Sig") s[[o]]$sig_used <- TRUE
    tally[[o]][[om]] <- (tally[[o]][[om]] %||% 0) + 1
    if (s[[o]]$points >= target)
      return(list(winner = o, possessions = n, score = c(s[[1]]$points, s[[2]]$points), tally = tally))
    if (!isTRUE(r$oreb)) ball <- d
  }
  list(winner = 0, possessions = cap, score = c(s[[1]]$points, s[[2]]$points), tally = tally)   # a draw (very rare)
})

# The game's own CPU brain (personality rules from app.R, plus its specialty if it has one)
cpu_picker <- in_game(function(me, opp, role, ctx) {
  if (role == "off") return(as.character(cpu_pick(me, opp, ctx)))
  dm <- cpu_def_pick(me, ctx)
  as.character(ds_call("ds_cpu_def", dm, me, dm))
})
# Only ever one offense move (rest when it can't pay); the smart CPU on defense
spam_off_picker <- function(move) with_game(function(me, opp, role, ctx) {
  if (role == "def") { dm <- cpu_def_pick(me, ctx); return(as.character(dm)) }
  m <- if (move == "Sig") sig_moves[[kind_of(me)]] else lo_call("lo_move", NULL, move) %||% moves[[move]]
  if (move == "Sig" && !sig_ready(me)) return(as.character(cpu_pick(me, opp, ctx)))
  if (me$stamina < m$cost) "Rest" else move
}, move = move)
# Only ever one defense (Rest when too tired); the smart CPU on offense.
# A specialty is used every time it's ready, the game's Contest/Block/Steal otherwise.
spam_def_picker <- function(def) with_game(function(me, opp, role, ctx) {
  if (role == "off") return(as.character(cpu_pick(me, opp, ctx)))
  if (startsWith(def, DS_PREFIX)) {
    id <- ds_ready(me)
    if (!is.null(id)) return(id)
    return(as.character(cpu_def_pick(me, ctx)))
  }
  cost <- def_moves[[def]]$cost
  if (me$stamina < cost) "Rest" else def
}, def = def)

wilson <- function(w, n, z = 1.96) {
  if (n == 0) return(c(NA, NA)); p <- w / n
  c((p + z^2/(2*n) - z * sqrt(p*(1-p)/n + z^2/(4*n^2))) / (1 + z^2/n),
    (p + z^2/(2*n) + z * sqrt(p*(1-p)/n + z^2/(4*n^2))) / (1 + z^2/n))
}
pct <- function(x) sprintf("%.0f%%", 100 * x)
run_jobs <- function(jobs, f) {
  out <- if (BS_CORES > 1) parallel::mclapply(jobs, f, mc.cores = BS_CORES, mc.set.seed = TRUE) else lapply(jobs, f)
  bad <- vapply(out, inherits, TRUE, "try-error")
  if (any(bad)) message(sum(bad), " jobs failed: ", conditionMessage(attr(out[[which(bad)[1]]], "condition")))
  do.call(rbind, out[!bad])
}

# Each creature's type (type_matchups.R), read off a real creature; "none" if it has no type
type_of <- setNames(vapply(KINDS, function(k) {
  t <- tryCatch(as.character(game$tm_type(new_side(1, k))), error = function(e) NA_character_)
  if (length(t) != 1 || is.na(t)) "none" else t
}, ""), KINDS)
LEGEND <- if (isTRUE(game$LQ_ON)) game$LQ_KIND else character(0)   # the legend quest creature is meant to be special

# ---- 3. Creature league --------------------------------------------------------
cat(sprintf("(%.1f min) ", as.numeric(difftime(Sys.time(), t_start, units = "mins")))); cat("\n[1/4] Creature league...\n")
pairs <- t(combn(KINDS, 2))
jobs <- list()
for (lv in BS_LEVELS) for (i in seq_len(nrow(pairs))) jobs[[length(jobs) + 1]] <- list(a = pairs[i, 1], b = pairs[i, 2], lv = lv)
league_job <- function(j) {
  w <- c(0, 0, 0); poss <- 0; tired <- 0; tot <- 0
  for (g in seq_len(BS_GAMES)) {
    r <- play_game(new_side(j$lv, j$a), new_side(j$lv, j$b), cpu_picker, cpu_picker, BS_TARGET, BS_CAP)
    w[r$winner + 1] <- w[r$winner + 1] + 1; poss <- poss + r$possessions
  }
  data.frame(a = j$a, b = j$b, level = j$lv, games = BS_GAMES, a_wins = w[2], b_wins = w[3], draws = w[1],
             possessions = poss, stringsAsFactors = FALSE)
}
league <- run_jobs(jobs, league_job)
write.csv(league, file.path(OUT_DIR, "creature_league_pairs.csv"), row.names = FALSE)

# per creature, per level
per <- do.call(rbind, lapply(KINDS, function(k) {
  do.call(rbind, lapply(c(BS_LEVELS, NA), function(lv) {
    L <- if (is.na(lv)) league else league[league$level == lv, ]
    wa <- sum(L$a_wins[L$a == k]); wb <- sum(L$b_wins[L$b == k])
    n  <- sum(L$games[L$a == k | L$b == k])
    ci <- wilson(wa + wb, n)
    data.frame(creature = k, type = type_of[[k]],
               level = if (is.na(lv)) "all" else as.character(lv), games = n, wins = wa + wb,
               win_rate = (wa + wb) / n, low = ci[1], high = ci[2], stringsAsFactors = FALSE)
  }))
}))
write.csv(per, file.path(OUT_DIR, "creature_win_rates.csv"), row.names = FALSE)

# head-to-head matrix (row beats column this often, all levels together)
h2h <- matrix(NA, length(KINDS), length(KINDS), dimnames = list(KINDS, KINDS))
for (i in seq_len(nrow(pairs))) {
  a <- pairs[i, 1]; b <- pairs[i, 2]; L <- league[league$a == a & league$b == b, ]
  h2h[a, b] <- sum(L$a_wins) / sum(L$games); h2h[b, a] <- sum(L$b_wins) / sum(L$games)
}
write.csv(round(h2h, 3), file.path(OUT_DIR, "head_to_head.csv"))
avg_poss <- sum(league$possessions) / sum(league$games)
draw_rate <- sum(league$draws) / sum(league$games)

# Type wheel check: how often the creature with the type edge wins
edge_w <- 0; edge_n <- 0
for (i in seq_len(nrow(pairs))) {
  a <- pairs[i, 1]; b <- pairs[i, 2]; L <- league[league$a == a & league$b == b, ]
  ab <- isTRUE(tryCatch(game$tm_beats(type_of[[a]], type_of[[b]]), error = function(e) FALSE))
  ba <- isTRUE(tryCatch(game$tm_beats(type_of[[b]], type_of[[a]]), error = function(e) FALSE))
  if (ab) { edge_w <- edge_w + sum(L$a_wins); edge_n <- edge_n + sum(L$games) }
  if (ba) { edge_w <- edge_w + sum(L$b_wins); edge_n <- edge_n + sum(L$games) }
}

# ---- 4. Move lab -----------------------------------------------------------------
cat(sprintf("(%.1f min) ", as.numeric(difftime(Sys.time(), t_start, units = "mins")))); cat("[2/4] Move lab...\n")
off_basic <- c("Jumper", "Three", "Drive")
off_learn <- if (isTRUE(game$LO_ON)) names(game$LO_MOVES) else character(0)
def_basic <- c("Contest", "Block", "Steal", "Rest")
def_spec  <- if (isTRUE(game$DS_ON)) paste0(game$DS_PREFIX, names(game$DS_SPECIALISTS)) else character(0)
lab_level <- 15
lab_jobs <- list()
for (k in KINDS) for (m in c(off_basic, off_learn, "Sig")) lab_jobs[[length(lab_jobs) + 1]] <- list(k = k, m = m)
lab_job <- function(j) {
  do.call(rbind, lapply(c(def_basic, def_spec), function(d) {
    pts <- 0; stl <- 0; ore <- 0; mk <- 0; shots <- 0; cost <- 0
    for (t in seq_len(BS_TRIALS)) {
      # the defender is a random creature at the same level, so a move is judged against the whole field
      att <- new_side(lab_level, j$k); def <- new_side(lab_level, sample(KINDS, 1))
      if (startsWith(d, game$DS_PREFIX)) { def$ds_earned <- sub(game$DS_PREFIX, "", d); def$ds_active <- def$ds_earned }
      r <- game$resolve_possession(att, def, j$m, d)
      pts <- pts + (r$att$points - att$points); stl <- stl + isTRUE(r$stolen); ore <- ore + isTRUE(r$oreb)
      if (!is.na(r$made)) { shots <- shots + 1; mk <- mk + r$made }
      cost <- cost + (att$stamina - r$att$stamina)
    }
    data.frame(creature = j$k, move = j$m, defense = sub(paste0("^", game$DS_PREFIX), "Spec: ", d),
               pts_per_try = pts / BS_TRIALS, make_rate = if (shots) mk / shots else NA,
               steal_rate = stl / BS_TRIALS, oreb_rate = ore / BS_TRIALS, stamina_cost = cost / BS_TRIALS,
               stringsAsFactors = FALSE)
  }))
}
lab <- run_jobs(lab_jobs, lab_job)
lab$move_name <- ifelse(lab$move == "Sig", vapply(lab$creature, function(k) game$sig_moves[[k]]$name %||% "Sig", ""), lab$move)
# a possession that keeps the ball (offensive board) is worth about one more try
lab$value <- lab$pts_per_try + lab$oreb_rate * ave(lab$pts_per_try, lab$creature, FUN = mean)
write.csv(lab, file.path(OUT_DIR, "move_lab.csv"), row.names = FALSE)

# ---- 5. One-move and one-defense tests -------------------------------------------
cat(sprintf("(%.1f min) ", as.numeric(difftime(Sys.time(), t_start, units = "mins")))); cat("[3/4] One-move and one-defense tests...\n")
spam_level <- 15
spam_jobs <- list()
for (m in c(off_basic, off_learn)) spam_jobs[[length(spam_jobs) + 1]] <- list(side = "off", what = m)
for (d in c(def_basic[1:3], def_spec)) spam_jobs[[length(spam_jobs) + 1]] <- list(side = "def", what = d)
spam_job <- function(j) {
  w <- 0; n <- 0
  for (k in KINDS) for (g in seq_len(BS_SPAM_GAMES)) {
    me <- new_side(spam_level, k); cpu <- new_side(spam_level, k)
    if (j$side == "def" && startsWith(j$what, game$DS_PREFIX)) { me$ds_earned <- sub(game$DS_PREFIX, "", j$what); me$ds_active <- me$ds_earned }
    pk <- if (j$side == "off") spam_off_picker(j$what) else spam_def_picker(j$what)
    r <- play_game(me, cpu, pk, cpu_picker, BS_TARGET, BS_CAP)
    w <- w + (r$winner == 1); n <- n + 1
  }
  ci <- wilson(w, n)
  data.frame(side = j$side, strategy = sub(paste0("^", game$DS_PREFIX), "Spec: ", j$what), games = n, wins = w,
             win_rate = w / n, low = ci[1], high = ci[2], stringsAsFactors = FALSE)
}
spam <- run_jobs(spam_jobs, spam_job)
write.csv(spam, file.path(OUT_DIR, "one_move_tests.csv"), row.names = FALSE)

# ---- 6. Flags -----------------------------------------------------------------------
allr <- per[per$level == "all", ]
flags <- list(); tweaks <- character(0)
strong <- allr[allr$win_rate >= BS_FLAG$creature_strong & allr$low > 0.5, ]
weak   <- allr[allr$win_rate <= BS_FLAG$creature_weak & allr$high < 0.5, ]
lvl_strong <- per[per$level != "all" & per$win_rate >= BS_FLAG$level_strong & per$low > 0.5 &
                  !(per$creature %in% strong$creature), ]
one_sided <- which(h2h >= BS_FLAG$matchup, arr.ind = TRUE)
spam_strong <- spam[spam$win_rate >= BS_FLAG$spam & spam$low > 0.5, ]

# Move lab: average over the defenses the game's CPU mixes (Contest, Block, Steal)
mv <- aggregate(value ~ creature + move + move_name, data = lab[lab$defense %in% c("Contest", "Block", "Steal"), ], FUN = mean)
mv_worst <- aggregate(value ~ creature + move + move_name, data = lab[lab$defense %in% c("Contest", "Block", "Steal", paste0("Spec: ", names(game$DS_SPECIALISTS))), ], FUN = min)
names(mv_worst)[4] <- "worst_value"
mv <- merge(mv, mv_worst)
best_basic <- aggregate(value ~ creature, data = mv[mv$move %in% off_basic, ], FUN = max)
names(best_basic)[2] <- "best_basic"
mv <- merge(mv, best_basic)
mv$edge <- mv$value / mv$best_basic - 1
move_strong <- mv[!(mv$move %in% c(off_basic, "Sig")) & mv$edge >= BS_FLAG$move_edge, ]
# Signature moves are once a game and meant to be big, so each one is judged against the other signatures
sigs <- mv[mv$move == "Sig", ]
sigs$vs_other_sigs <- sigs$value / median(sigs$value) - 1
sig_strong <- sigs[sigs$vs_other_sigs >= 0.25, ]
# a move that beats the creature's best basic move even against the defense that stops it best
move_proof  <- mv[!(mv$move %in% off_basic) & mv$move != "Sig" & mv$worst_value >= mv$best_basic, ]
write.csv(mv, file.path(OUT_DIR, "move_summary.csv"), row.names = FALSE)

# ---- 7. What-if tweaks for flagged creatures ----------------------------------------------
cat(sprintf("(%.1f min) ", as.numeric(difftime(Sys.time(), t_start, units = "mins")))); cat("[4/4] What-if tweaks...\n")
top_stat <- function(k) { b <- game$species[[k]]; s <- c(shooting = b$shooting, speed = b$speed, defense = b$defense); names(s)[which.max(s)] }
whatif <- NULL
wi_kinds <- unique(c(strong$creature, lvl_strong$creature))
if (length(wi_kinds)) {
  wi_jobs <- list()
  for (k in wi_kinds) for (by in c(0, -5, -10)) wi_jobs[[length(wi_jobs) + 1]] <- list(k = k, by = by)
  wi_job <- function(j) {
    st <- top_stat(j$k); w <- 0; n <- 0
    for (lv in BS_LEVELS) for (o in setdiff(KINDS, j$k)) for (g in seq_len(BS_WHATIF)) {
      r <- play_game(new_side(lv, j$k, list(stat = st, by = j$by)), new_side(lv, o), cpu_picker, cpu_picker, BS_TARGET, BS_CAP)
      w <- w + (r$winner == 1); n <- n + 1
    }
    data.frame(creature = j$k, stat = st, change = j$by, games = n, win_rate = w / n, stringsAsFactors = FALSE)
  }
  whatif <- run_jobs(wi_jobs, wi_job)
  write.csv(whatif, file.path(OUT_DIR, "what_if.csv"), row.names = FALSE)
}

# What-if for flagged moves and defenses: shrink the edge that makes them strong
#   a learned move: its bonus against defenses (vs) at half and at zero
#   Block: its penalties on shots (block_mod) at 80% and 60%
#   a specialty: its shot penalties (dmod) or steal boost at 80% and 60%
spam_wi <- NULL
wi_strats <- spam_strong$strategy
if (length(wi_strats)) {
  sw_jobs <- list()
  for (st in wi_strats) for (sc in c(1, 0.5, 0)) sw_jobs[[length(sw_jobs) + 1]] <- list(st = st, sc = sc)
  shrink <- function(st, sc) {
    if (st %in% names(game$LO_MOVES)) {
      lm <- game$LO_MOVES[[st]]; lm$vs <- lapply(lm$vs, function(v) if (v > 0) v * sc else v)
      game$LO_MOVES[[st]] <- lm
      return(sprintf("its bonus vs defenses x%.1f", sc))
    }
    k <- if (st == "Block") "block" else sub("^Spec: ", "", st)
    f <- 1 - 0.4 * (1 - sc)   # 1, 0.8, 0.6
    if (k == "block") { game$block_mod <- game$block_mod * f; return(sprintf("Block's shot penalties x%.1f", f)) }
    sp <- game$DS_SPECIALISTS[[k]]
    if (!is.null(sp$dmod)) sp$dmod <- sp$dmod * f
    if (!is.null(sp$steal_boost)) sp$steal_boost <- 1 + (sp$steal_boost - 1) * f
    if (!is.null(sp$sig_drive)) { sp$sig_drive <- sp$sig_drive * f; sp$sig_shot <- sp$sig_shot * f }
    game$DS_SPECIALISTS[[k]] <- sp
    sprintf("its shot penalties x%.1f", f)
  }
  sw_job <- function(j) {
    keep <- list(lo = game$LO_MOVES, bm = game$block_mod, ds = game$DS_SPECIALISTS)
    on.exit({ game$LO_MOVES <- keep$lo; game$block_mod <- keep$bm; game$DS_SPECIALISTS <- keep$ds }, add = TRUE)
    what <- if (j$sc == 1) "as is" else shrink(j$st, j$sc)
    id <- if (startsWith(j$st, "Spec: ")) paste0(game$DS_PREFIX, sub("^Spec: ", "", j$st)) else j$st
    side <- if (j$st %in% c(off_basic, off_learn)) "off" else "def"
    w <- 0; n <- 0
    for (k in KINDS) for (g in seq_len(BS_SPAM_GAMES)) {
      me <- new_side(spam_level, k); cpu <- new_side(spam_level, k)
      if (side == "def" && startsWith(id, game$DS_PREFIX)) { me$ds_earned <- sub(game$DS_PREFIX, "", id); me$ds_active <- me$ds_earned }
      pk <- if (side == "off") spam_off_picker(id) else spam_def_picker(id)
      r <- play_game(me, cpu, pk, cpu_picker, BS_TARGET, BS_CAP)
      w <- w + (r$winner == 1); n <- n + 1
    }
    data.frame(strategy = j$st, scale = j$sc, change = what, games = n, win_rate = w / n, stringsAsFactors = FALSE)
  }
  spam_wi <- run_jobs(sw_jobs, sw_job)
  write.csv(spam_wi, file.path(OUT_DIR, "what_if_moves.csv"), row.names = FALSE)
}

# ---- 8. Report ---------------------------------------------------------------------------
total_games <- sum(league$games) + sum(spam$games) + (if (is.null(whatif)) 0 else sum(whatif$games)) +
  (if (is.null(spam_wi)) 0 else sum(spam_wi$games))
L <- c(
  "Court Legends balance report",
  sprintf("Run: %s, %s games and %s single possessions, %.1f minutes, seed %d%s",
          format(Sys.time(), "%Y-%m-%d %H:%M"), format(total_games, big.mark = ","),
          format(nrow(lab) * BS_TRIALS, big.mark = ","), as.numeric(difftime(Sys.time(), t_start, units = "mins")),
          BS_SEED, if (QUICK) " (quick run)" else ""),
  sprintf("Creatures: %d. Levels: %s. Games to %d, both sides the game's own CPU at the same level.",
          length(KINDS), paste(BS_LEVELS, collapse = ", "), BS_TARGET),
  sprintf("Average game: %.0f possessions. Draws (no winner by %d possessions): %s.", avg_poss, BS_CAP, pct(draw_rate)),
  if (edge_n) sprintf("Type wheel: the creature with the type edge won %s of %s games.", pct(edge_w / edge_n), format(edge_n, big.mark = ",")) else NULL,
  "", "== Flags ==")
n_flags <- 0
add <- function(...) { L <<- c(L, sprintf(...)); n_flags <<- n_flags + 1 }
for (i in seq_len(nrow(strong))) add("TOO STRONG creature: %s wins %s of its games (range %s-%s).%s",
                                     strong$creature[i], pct(strong$win_rate[i]), pct(strong$low[i]), pct(strong$high[i]),
                                     if (strong$creature[i] %in% LEGEND) " It's the legend from the legend quest, so this may be on purpose." else "")
for (i in seq_len(nrow(lvl_strong))) add("TOO STRONG at Lv %s: %s wins %s there.", lvl_strong$level[i], lvl_strong$creature[i], pct(lvl_strong$win_rate[i]))
nice <- function(st) vapply(st, function(x) if (startsWith(x, "Spec: ")) game$DS_SPECIALISTS[[sub("^Spec: ", "", x)]]$name %||% x else x, "")
for (i in seq_len(nrow(spam_strong))) add("TOO STRONG %s: always using %s beats the smart CPU %s of the time.",
                                          if (spam_strong$side[i] == "off") "move" else "defense", nice(spam_strong$strategy[i]), pct(spam_strong$win_rate[i]))
for (i in seq_len(nrow(sig_strong))) add("STRONG signature: %s's %s scores %s more per try than the middle signature move (%.2f vs %.2f points).",
                                         sig_strong$creature[i], sig_strong$move_name[i], pct(sig_strong$vs_other_sigs[i]), sig_strong$value[i], median(sigs$value))
for (i in seq_len(nrow(move_strong))) add("STRONG move: %s's %s scores %s more per try than its best basic move.",
                                          move_strong$creature[i], move_strong$move_name[i], pct(move_strong$edge[i]))
if (nrow(move_proof)) for (m in unique(move_proof$move)) add("NO COUNTER: %s beats the best basic move even against the defense that stops it best, for %d of %d creatures.",
                                                         m, sum(move_proof$move == m), length(KINDS))
if (nrow(one_sided)) for (i in seq_len(nrow(one_sided))) add("ONE-SIDED matchup: %s beats %s %s of the time.",
                                                         KINDS[one_sided[i, 1]], KINDS[one_sided[i, 2]], pct(h2h[one_sided[i, 1], one_sided[i, 2]]))
for (i in seq_len(nrow(weak))) add("TOO WEAK creature: %s wins only %s of its games.", weak$creature[i], pct(weak$win_rate[i]))
if (n_flags == 0) L <- c(L, "Nothing crossed a flag line.")

L <- c(L, "", "== Creature win rates (all levels) ==")
ord <- allr[order(-allr$win_rate), ]
for (i in seq_len(nrow(ord))) {
  lv <- per[per$creature == ord$creature[i] & per$level != "all", ]
  L <- c(L, sprintf("%-12s %-6s %s  (Lv %s)", ord$creature[i], ord$type[i], pct(ord$win_rate[i]),
                    paste(sprintf("%s: %s", lv$level, pct(lv$win_rate)), collapse = ", ")))
}
L <- c(L, "", "== One-move and one-defense tests (Lv 15, vs the smart CPU, same creature) ==")
for (i in seq_len(nrow(spam))) L <- c(L, sprintf("%-8s %-22s %s", if (spam$side[i] == "off") "Offense" else "Defense", nice(spam$strategy[i]), pct(spam$win_rate[i])))
L <- c(L, "", "== Signature moves: points per try vs Contest, Block and Steal, Lv 15 ==")
so <- sigs[order(-sigs$value), ]
for (i in seq_len(nrow(so))) L <- c(L, sprintf("%-12s %-14s %.2f", so$creature[i], so$move_name[i], so$value[i]))
L <- c(L, "", "== Moves: points per try vs the CPU's usual defenses, Lv 15, averaged over creatures ==")
mavg <- aggregate(cbind(value, edge) ~ move, data = mv, FUN = mean)
mavg <- mavg[order(-mavg$value), ]
for (i in seq_len(nrow(mavg))) L <- c(L, sprintf("%-16s %.2f points per try (%+.0f%% vs each creature's best basic move)",
                                             mavg$move[i], mavg$value[i], 100 * mavg$edge[i]))
if (!is.null(whatif)) {
  L <- c(L, "", "== What-if (simulator copy only, the game is unchanged) ==")
  for (k in unique(whatif$creature)) {
    W <- whatif[whatif$creature == k, ]
    L <- c(L, sprintf("%s, %s: as is %s, -5 %s, -10 %s", k, W$stat[1], pct(W$win_rate[W$change == 0]),
                      pct(W$win_rate[W$change == -5]), pct(W$win_rate[W$change == -10])))
  }
}
if (!is.null(spam_wi)) {
  L <- c(L, "", "== What-if for flagged moves and defenses (always using it vs the smart CPU) ==")
  for (st in unique(spam_wi$strategy)) {
    W <- spam_wi[spam_wi$strategy == st, ]
    L <- c(L, sprintf("%s: as is %s; %s: %s; %s: %s", nice(st), pct(W$win_rate[W$scale == 1]),
                      W$change[W$scale == 0.5], pct(W$win_rate[W$scale == 0.5]), W$change[W$scale == 0], pct(W$win_rate[W$scale == 0])))
  }
}
L <- c(L, "", "Flag lines (change BS_FLAG in balance_sim.R): creature strong >= 58% overall or >= 65% at one level,",
       "weak <= 42%, matchup >= 85%, one-move or one-defense >= 58% vs the CPU, learned move +15% per try,\n signature move +25% over the middle signature.",
       "A flag needs the whole 95% range on the same side of 50% for win rates.")
writeLines(L, file.path(OUT_DIR, "balance_report.txt"))
cat("\n", paste(L, collapse = "\n"), "\n", sep = "")

# ---- 9. Charts (base R, no extra packages) ---------------------------------------------------
BLUE <- "#257de0"; RED <- "#ec4647"; INK <- "#191919"; INK2 <- "#666666"; GRID <- "#e5e5e5"
png(file.path(OUT_DIR, "creature_win_rates.png"), width = 1100, height = 760, res = 120)
par(mar = c(4.2, 8.5, 3.2, 5.5), family = "sans", col.axis = INK2, col.lab = INK2, fg = INK2)
o <- allr[order(allr$win_rate), ]
cols <- ifelse(o$creature %in% strong$creature, RED, BLUE)
bp <- barplot(100 * o$win_rate, horiz = TRUE, names.arg = o$creature, las = 1, col = cols, border = NA,
              xlim = c(0, 100), xlab = "Win rate against every other creature (%)", space = 0.35, cex.names = 0.9)
abline(v = seq(0, 100, 10), col = GRID, lwd = 1); abline(v = 50, col = INK2, lwd = 1.5, lty = 2)
barplot(100 * o$win_rate, horiz = TRUE, col = cols, border = NA, add = TRUE, axes = FALSE, space = 0.35, names.arg = rep("", nrow(o)))
segments(100 * o$low, bp, 100 * o$high, bp, col = INK, lwd = 1.2)
text(pmax(100 * o$high, 100 * o$win_rate) + 1.5, bp, paste0(round(100 * o$win_rate), "%",
     ifelse(o$creature %in% strong$creature, "  too strong", "")), adj = 0, cex = 0.8, col = INK, xpd = TRUE)
title(main = "Court Legends: who wins the creature league", adj = 0, col.main = INK, font.main = 2, cex.main = 1.1)
mtext(sprintf("Lv %s, both sides the game's CPU. Dashed line = even. Lines on bars = 95%% range.", paste(BS_LEVELS, collapse = "/")),
      side = 3, line = 0.3, adj = 0, cex = 0.75, col = INK2)
dev.off()

png(file.path(OUT_DIR, "head_to_head.png"), width = 1100, height = 1000, res = 120)
par(mar = c(7.5, 8.5, 3.2, 2), col.axis = INK2, fg = INK2)
o2 <- order(-allr$win_rate[match(KINDS, allr$creature)]); M <- h2h[o2, o2]
pal <- colorRampPalette(c("#257de0", "#f2f2f2", "#f47230"))(101)
image(seq_len(ncol(M)), seq_len(nrow(M)), t(M[nrow(M):1, ]), col = pal, zlim = c(0, 1), axes = FALSE, xlab = "", ylab = "")
axis(1, at = seq_len(ncol(M)), labels = colnames(M), las = 2, cex.axis = 0.8, tick = FALSE)
axis(2, at = seq_len(nrow(M)), labels = rev(rownames(M)), las = 1, cex.axis = 0.8, tick = FALSE)
for (i in seq_len(nrow(M))) for (j in seq_len(ncol(M))) if (!is.na(M[i, j]))
  text(j, nrow(M) - i + 1, round(100 * M[i, j]), cex = 0.65, col = INK)
title(main = "Head to head: how often the row creature beats the column creature (%)", adj = 0, col.main = INK, cex.main = 1)
dev.off()

png(file.path(OUT_DIR, "one_move_tests.png"), width = 1100, height = 700, res = 120)
par(mar = c(4.2, 11, 3.2, 5.5), col.axis = INK2, fg = INK2)
o3 <- spam[order(spam$win_rate), ]
lab3 <- paste(ifelse(o3$side == "off", "Only", "Only D:"), nice(o3$strategy))
cols3 <- ifelse(o3$win_rate >= BS_FLAG$spam & o3$low > 0.5, RED, BLUE)
bp3 <- barplot(100 * o3$win_rate, horiz = TRUE, names.arg = lab3, las = 1, col = cols3, border = NA, xlim = c(0, 100),
               xlab = "Win rate against the game's smart CPU, same creature and level (%)", space = 0.35, cex.names = 0.85)
abline(v = 50, col = INK2, lwd = 1.5, lty = 2)
text(100 * o3$win_rate + 1.5, bp3, paste0(round(100 * o3$win_rate), "%"), adj = 0, cex = 0.8, col = INK, xpd = TRUE)
title(main = "Spamming one move or one defense", adj = 0, col.main = INK, cex.main = 1.1)
mtext("Red = beats the smart CPU often enough to flag. Lv 15, every creature.", side = 3, line = 0.3, adj = 0, cex = 0.75, col = INK2)
dev.off()

cat(sprintf("\nDone in %.1f minutes. Report, tables and charts in %s\n", as.numeric(difftime(Sys.time(), t_start, units = "mins")), OUT_DIR))
