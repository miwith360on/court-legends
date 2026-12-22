# ============================================================
# Court Legends  -  AI rival training (self-play reinforcement learning)
#
# Run this on your laptop, never on shinyapps.io. From the game folder:
#   Rscript ai_rival_training/train_ai_rival.R            (short test run)
#   Rscript ai_rival_training/train_ai_rival.R 200 64     (200 updates x 64 games)
# or in RStudio: setwd() to the game folder and source() this file.
#
# What it does
#   1. Loads the real game rules from app.R and every module, exactly as the
#      live game does (resolve_possession, stamina, types, On Fire, and-ones,
#      weight room, evolutions, new creatures...). Nothing is copied or redone,
#      so when a rule changes, the next training run plays by the new rule.
#   2. Plays 1v1 games to 11 where the AI plays itself. Every pick it makes is
#      remembered with what it could see at the time.
#   3. After each batch of games it nudges the network toward the picks that
#      ended in wins and away from the ones that ended in losses (a policy
#      gradient, "actor-critic": the value head guesses who's winning so a
#      pick is judged against that guess, not just the final score).
#   4. Every few batches it plays the game's current CPU (cpu_pick() and
#      cpu_def_pick(), the personality rules) and random moves, and logs the
#      win rate. That's the chart.
#   5. Saves the brain as plain R numbers in ai_rival_brain.rds (game folder),
#      the log in ai_rival_training/training_log.csv and the chart in
#      ai_rival_training/win_rate.png.
#
# Same limits as the player: both sides are built by make_cpu() at the same
# level, the brain sees only what a player sees (ar_features() in ai_rival.R),
# and it can only pick moves it can pay for.
#
# Backends: it trains with torch when the torch package is installed
# (install.packages("torch"); the first library(torch) downloads its engine).
# Without torch it uses a plain R version of the same network and the same
# math, so the script still runs anywhere. Force one with
#   Sys.setenv(AR_BACKEND = "torch")  or  Sys.setenv(AR_BACKEND = "base")
# ============================================================

args <- commandArgs(trailingOnly = TRUE)
N_UPDATES   <- if (length(args) >= 1) as.integer(args[[1]]) else 40    # batches of self-play
GAMES_PER   <- if (length(args) >= 2) as.integer(args[[2]]) else 64    # self-play games per batch
EVAL_EVERY  <- 4                                                        # batches between check-ups
EVAL_GAMES  <- 200                                                      # games per check-up
HIDDEN      <- 64
LR          <- 3e-3
ENTROPY     <- 0.01     # keeps it trying things early on
VALUE_COEF  <- 0.5
TARGET      <- 11       # first to 11, like a normal 1v1
LEVELS      <- 1:30     # both sides at the same level (one side may be 1 off)
SEED        <- 2027

stopifnot(file.exists("app.R"), file.exists("ai_rival.R"))
OUT_DIR <- "ai_rival_training"
dir.create(OUT_DIR, showWarnings = FALSE)
set.seed(SEED)

# ---- 1. Load the real game -------------------------------------------------
# Every top-level line of app.R except the final shinyApp() call, so the
# modules load and wrap the battle functions exactly like the live game.
game <- new.env()
suppressMessages(suppressWarnings({
  for (e in parse("app.R", keep.source = FALSE)) {
    if (is.call(e) && identical(e[[1]], as.name("shinyApp"))) next
    tryCatch(eval(e, game), error = function(err) message("Skipped a line of app.R: ", conditionMessage(err)))
  }
  sys.source("ai_rival.R", envir = game)
}))
in_game <- function(f) { environment(f) <- game; f }
KINDS <- names(game$species)
cat(sprintf("Loaded the game: %d species, modules on: %s\n", length(KINDS),
            paste(sub("_ON$", "", grep("_ON$", ls(game), value = TRUE)[
              vapply(grep("_ON$", ls(game), value = TRUE), function(n) isTRUE(get(n, game)), TRUE)]), collapse = " ")))

# ---- 2. A 1v1 game, possession by possession ---------------------------------
# A "picker" is function(me, opp, role, ctx) -> move name.
new_side <- in_game(function(level, kind) {
  cr <- make_cpu(level, kind = kind)
  cr$points <- 0; cr$stamina <- cr$max_stamina; cr$sig_used <- FALSE; cr$of_streak <- 0
  cr
})

play_game <- in_game(function(s1, s2, pick1, pick2, target = 11, cap = 300) {
  s <- list(s1, s2); pick <- list(pick1, pick2)
  read_off <- list(list(), list()); read_def <- list(list(), list())
  ball <- sample(1:2, 1)
  for (n in seq_len(cap)) {
    o <- ball; d <- 3 - ball
    ctx_o <- list(my = s[[o]]$points, opp = s[[d]]$points, target = target, read = read_def[[d]], player = s[[d]])
    ctx_d <- list(my = s[[d]]$points, opp = s[[o]]$points, target = target, read = read_off[[o]], player = s[[o]])
    om <- as.character(pick[[o]](s[[o]], s[[d]], "off", ctx_o))
    dm <- as.character(pick[[d]](s[[d]], s[[o]], "def", ctx_d))
    read_off[[o]][[om]] <- (read_off[[o]][[om]] %||% 0) + 1
    read_def[[d]][[dm]] <- (read_def[[d]][[dm]] %||% 0) + 1
    r <- resolve_possession(s[[o]], s[[d]], om, dm)
    s[[o]] <- r$att; s[[d]] <- r$def
    if (om == "Sig") s[[o]]$sig_used <- TRUE
    if (s[[o]]$points >= target) return(list(winner = o, possessions = n, score = c(s[[1]]$points, s[[2]]$points)))
    if (!isTRUE(r$oreb)) ball <- d
  }
  list(winner = 0, possessions = cap, score = c(s[[1]]$points, s[[2]]$points))   # a draw (very rare)
})

# The game's current CPU: personality rules from app.R
cpu_picker <- in_game(function(me, opp, role, ctx) {
  m <- if (role == "off") cpu_pick(me, opp, ctx) else cpu_def_pick(me, ctx)
  as.character(m)
})
# Random moves (only ones it can pay for)
random_picker <- in_game(function(me, opp, role, ctx) {
  acts <- if (role == "off") AR_OFF_ACTIONS else AR_DEF_ACTIONS
  ok <- ar_mask(me, role)
  if (sum(ok) == 1) acts[ok] else sample(acts[ok], 1)
})
# The brain, remembering what it saw and what it picked
brain_picker <- function(brain, memory = NULL, temp = 1) {
  env <- new.env(parent = game)   # sees the game's functions and this brain
  env$brain <- brain; env$memory <- memory; env$temp <- temp
  f <- function(me, opp, role, ctx) {
    acts <- if (role == "off") AR_OFF_ACTIONS else AR_DEF_ACTIONS
    x <- ar_features(me, opp, role, ctx)
    mask <- ar_mask(me, role)
    p <- ar_probs(brain, x, role, mask, temp)
    a <- sample(seq_along(acts), 1, prob = p)
    if (!is.null(memory)) memory$add(x, role, mask, a)
    acts[a]
  }
  environment(f) <- env
  f
}
new_memory <- function() {
  e <- new.env(); e$x <- list(); e$role <- character(0); e$mask <- list(); e$a <- integer(0)
  e$add <- function(x, role, mask, a) {
    e$x[[length(e$x) + 1]] <- x; e$role <- c(e$role, role)
    e$mask[[length(e$mask) + 1]] <- mask; e$a <- c(e$a, a)
  }
  e
}
random_match <- function() {
  lv <- sample(LEVELS, 1)
  list(a = new_side(lv, sample(KINDS, 1)), b = new_side(max(1, lv + sample(-1:1, 1)), sample(KINDS, 1)))
}

# ---- 3. The network (the same shape in both backends) -------------------------
N_IN <- length(game$AR_FEATURES); N_OFF <- length(game$AR_OFF_ACTIONS); N_DEF <- length(game$AR_DEF_ACTIONS)

# Turn a batch of memories into matrices
batch_of <- function(mems, returns) {
  x <- do.call(rbind, unlist(lapply(mems, function(m) m$x), recursive = FALSE))
  role <- unlist(lapply(mems, function(m) m$role))
  a <- unlist(lapply(mems, function(m) m$a))
  masks <- unlist(lapply(mems, function(m) m$mask), recursive = FALSE)
  is_off <- role == "off"
  m_off <- matrix(0, nrow(x), N_OFF); m_def <- matrix(0, nrow(x), N_DEF)
  a_off <- matrix(0, nrow(x), N_OFF); a_def <- matrix(0, nrow(x), N_DEF)
  for (i in seq_len(nrow(x))) {
    if (is_off[i]) { m_off[i, ] <- masks[[i]]; a_off[i, a[i]] <- 1 } else { m_def[i, ] <- masks[[i]]; a_def[i, a[i]] <- 1 }
  }
  list(x = x, is_off = is_off, m_off = m_off, m_def = m_def, a_off = a_off, a_def = a_def,
       ret = unlist(Map(function(m, r) rep(r, length(m$a)), mems, returns)))
}

backend <- Sys.getenv("AR_BACKEND", "")
if (backend == "") backend <- if (requireNamespace("torch", quietly = TRUE) && isTRUE(tryCatch(torch::torch_is_installed(), error = function(e) FALSE))) "torch" else "base"
cat(sprintf("Training backend: %s\n", backend))

if (backend == "torch") {
  library(torch)
  torch_manual_seed(SEED)
  ArNet <- nn_module(
    initialize = function(n_in, h, n_off, n_def) {
      self$l1 <- nn_linear(n_in, h); self$l2 <- nn_linear(h, h)
      self$off <- nn_linear(h, n_off); self$def <- nn_linear(h, n_def); self$v <- nn_linear(h, 1)
    },
    forward = function(x) {
      h <- nnf_relu(self$l2(nnf_relu(self$l1(x))))
      list(off = self$off(h), def = self$def(h), v = self$v(h)$squeeze(2))
    })
  net <- ArNet(N_IN, HIDDEN, N_OFF, N_DEF)
  opt <- optim_adam(net$parameters, lr = LR)
  ft <- function(m) torch_tensor(m, dtype = torch_float())
  W <- function(l) t(as_array(l$weight$detach()))   # torch keeps (out, in); the game uses x %*% W
  B <- function(l) as.numeric(as_array(l$bias$detach()))
  get_brain <- function() list(W1 = W(net$l1), b1 = B(net$l1), W2 = W(net$l2), b2 = B(net$l2),
                               Woff = W(net$off), boff = B(net$off), Wdef = W(net$def), bdef = B(net$def),
                               Wv = W(net$v), bv = B(net$v))
  update <- function(b) {
    out <- net(ft(b$x))
    lp_off <- nnf_log_softmax(out$off + ft((1 - b$m_off) * -1e9), dim = 2)
    lp_def <- nnf_log_softmax(out$def + ft((1 - b$m_def) * -1e9), dim = 2)
    is_off <- ft(as.numeric(b$is_off)); is_def <- 1 - is_off
    logp <- (lp_off * ft(b$a_off))$sum(dim = 2) * is_off + (lp_def * ft(b$a_def))$sum(dim = 2) * is_def
    ent  <- -(lp_off$exp() * lp_off * ft(b$m_off))$sum(dim = 2) * is_off -
             (lp_def$exp() * lp_def * ft(b$m_def))$sum(dim = 2) * is_def
    ret <- ft(b$ret); adv <- (ret - out$v)$detach()
    loss <- -(logp * adv)$mean() + VALUE_COEF * ((out$v - ret)^2)$mean() - ENTROPY * ent$mean()
    opt$zero_grad(); loss$backward()
    nn_utils_clip_grad_norm_(net$parameters, 1)
    opt$step()
    loss$item()
  }
} else {
  # Plain R: same layers, same loss, gradients worked out by hand, Adam steps
  init <- function(n_in, n_out) { k <- 1 / sqrt(n_in); list(W = matrix(runif(n_in * n_out, -k, k), n_in, n_out), b = runif(n_out, -k, k)) }
  L1 <- init(N_IN, HIDDEN); L2 <- init(HIDDEN, HIDDEN); LO <- init(HIDDEN, N_OFF); LD <- init(HIDDEN, N_DEF); LV <- init(HIDDEN, 1)
  P <- list(W1 = L1$W, b1 = L1$b, W2 = L2$W, b2 = L2$b, Woff = LO$W, boff = LO$b, Wdef = LD$W, bdef = LD$b, Wv = LV$W, bv = LV$b)
  adam_m <- lapply(P, function(p) p * 0); adam_v <- adam_m; adam_t <- 0
  get_brain <- function() P
  msoftmax <- function(z, m) { z[m == 0] <- -Inf; z <- z - apply(z, 1, max); e <- exp(z); e / rowSums(e) }
  update <- function(b) {
    n <- nrow(b$x); x <- b$x
    a1 <- sweep(x %*% P$W1, 2, P$b1, "+"); h1 <- pmax(a1, 0)
    a2 <- sweep(h1 %*% P$W2, 2, P$b2, "+"); h2 <- pmax(a2, 0)
    zo <- sweep(h2 %*% P$Woff, 2, P$boff, "+"); zd <- sweep(h2 %*% P$Wdef, 2, P$bdef, "+")
    v <- drop(h2 %*% P$Wv) + P$bv
    po <- msoftmax(zo, b$m_off + !b$is_off); pd <- msoftmax(zd, b$m_def + b$is_off)   # rows of the other role are just placeholders
    lpo <- ifelse(po > 0, log(po), 0); lpd <- ifelse(pd > 0, log(pd), 0)
    Ho <- -rowSums(po * lpo); Hd <- -rowSums(pd * lpd)
    adv <- b$ret - v
    # d loss / d logits: -adv * (onehot - p) + ENTROPY * p * (log p + H), averaged over the batch
    go <- (-adv * (b$a_off - po) + ENTROPY * po * (lpo + Ho)) * b$is_off / n
    gd <- (-adv * (b$a_def - pd) + ENTROPY * pd * (lpd + Hd)) * (!b$is_off) / n
    gv <- 2 * VALUE_COEF * (v - b$ret) / n
    g2 <- (go %*% t(P$Woff) + gd %*% t(P$Wdef) + gv %*% t(P$Wv)) * (a2 > 0)
    g1 <- (g2 %*% t(P$W2)) * (a1 > 0)
    G <- list(W1 = t(x) %*% g1, b1 = colSums(g1), W2 = t(h1) %*% g2, b2 = colSums(g2),
              Woff = t(h2) %*% go, boff = colSums(go), Wdef = t(h2) %*% gd, bdef = colSums(gd),
              Wv = t(h2) %*% matrix(gv), bv = sum(gv))
    nrm <- sqrt(sum(vapply(G, function(g) sum(g^2), 0)))
    if (nrm > 1) G <- lapply(G, function(g) g / nrm)
    adam_t <<- adam_t + 1
    for (k in names(P)) {
      adam_m[[k]] <<- 0.9 * adam_m[[k]] + 0.1 * G[[k]]
      adam_v[[k]] <<- 0.999 * adam_v[[k]] + 0.001 * G[[k]]^2
      mh <- adam_m[[k]] / (1 - 0.9^adam_t); vh <- adam_v[[k]] / (1 - 0.999^adam_t)
      P[[k]] <<- P[[k]] - LR * mh / (sqrt(vh) + 1e-8)
    }
    -mean((rowSums(lpo * b$a_off) * b$is_off + rowSums(lpd * b$a_def) * !b$is_off) * adv) +
      VALUE_COEF * mean((v - b$ret)^2) - ENTROPY * mean(Ho * b$is_off + Hd * !b$is_off)
  }
}

# ---- 4. Check-ups: the brain against the game's CPU and random moves ----------
win_rate <- function(brain, opp_picker, games = EVAL_GAMES) {
  wins <- 0
  for (g in seq_len(games)) {
    m <- random_match()
    me_first <- g %% 2 == 0                      # swap sides so neither always gets the better creature
    s1 <- if (me_first) m$a else m$b; s2 <- if (me_first) m$b else m$a
    res <- play_game(s1, s2, brain_picker(brain, temp = game$AR_TEMP), opp_picker, TARGET)
    wins <- wins + (res$winner == 1) + 0.5 * (res$winner == 0)
  }
  wins / games
}

log_rows <- list()
check_up <- function(update_no, games_played, loss = NA) {
  br <- get_brain()
  vc <- win_rate(br, cpu_picker); vr <- win_rate(br, random_picker)
  log_rows[[length(log_rows) + 1]] <<- data.frame(update = update_no, self_play_games = games_played,
                                                   win_vs_cpu = vc, win_vs_random = vr, loss = loss)
  cat(sprintf("after %5d self-play games: %4.1f%% vs the game's CPU, %4.1f%% vs random moves\n",
              games_played, 100 * vc, 100 * vr))
}

# ---- 5. Train -------------------------------------------------------------------
t0 <- Sys.time()
check_up(0, 0)
games_played <- 0; poss <- 0
for (u in seq_len(N_UPDATES)) {
  br <- get_brain()
  mems <- list(); rets <- numeric(0)
  for (g in seq_len(GAMES_PER)) {
    m <- random_match(); m1 <- new_memory(); m2 <- new_memory()
    res <- play_game(m$a, m$b, brain_picker(br, m1), brain_picker(br, m2), TARGET)
    r1 <- if (res$winner == 1) 1 else if (res$winner == 2) -1 else 0
    mems <- c(mems, list(m1, m2)); rets <- c(rets, r1, -r1)
    poss <- poss + res$possessions
  }
  games_played <- games_played + GAMES_PER
  loss <- update(batch_of(mems, rets))
  if (u %% EVAL_EVERY == 0 || u == N_UPDATES) check_up(u, games_played, loss)
}
mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
log <- do.call(rbind, log_rows)

# ---- 6. Save the brain as plain R numbers --------------------------------------
brain <- c(get_brain(), list(
  features = game$AR_FEATURES, off_actions = game$AR_OFF_ACTIONS, def_actions = game$AR_DEF_ACTIONS,
  info = list(trained = format(Sys.time(), "%Y-%m-%d %H:%M"), backend = backend,
              self_play_games = games_played, possessions = poss, minutes = round(mins, 1),
              final_win_vs_cpu = tail(log$win_vs_cpu, 1), final_win_vs_random = tail(log$win_vs_random, 1),
              species = KINDS, levels = range(LEVELS), target = TARGET, seed = SEED)))
brain[c("W1", "W2", "Woff", "Wdef", "Wv")] <- lapply(brain[c("W1", "W2", "Woff", "Wdef", "Wv")], function(m) { m <- as.matrix(m); storage.mode(m) <- "double"; m })
saveRDS(brain, "ai_rival_brain.rds")
write.csv(log, file.path(OUT_DIR, "training_log.csv"), row.names = FALSE)

# ---- 7. The chart ------------------------------------------------------------------
png(file.path(OUT_DIR, "win_rate.png"), width = 1000, height = 600, res = 120)
par(mar = c(4.5, 4.5, 3.5, 1), family = "sans", las = 1, bty = "n")
plot(NA, xlim = c(0, max(log$self_play_games)), ylim = c(0, 100),
     xlab = "Self-play games so far", ylab = "Win rate (%)", axes = FALSE,
     main = "AI rival: win rate while it trains")
axis(1, col = "grey70", col.axis = "grey25"); axis(2, at = seq(0, 100, 25), col = "grey70", col.axis = "grey25")
abline(h = seq(0, 100, 25), col = "grey92"); abline(h = 50, col = "grey60", lty = 2)
lines(log$self_play_games, 100 * log$win_vs_random, col = "#f47230", lwd = 2.5)
points(log$self_play_games, 100 * log$win_vs_random, col = "#f47230", pch = 16)
lines(log$self_play_games, 100 * log$win_vs_cpu, col = "#257de0", lwd = 3)
points(log$self_play_games, 100 * log$win_vs_cpu, col = "#257de0", pch = 16)
legend("bottomright", c("vs the game's CPU", "vs random moves"), col = c("#257de0", "#f47230"),
       lwd = c(3, 2.5), pch = 16, bty = "n", text.col = "grey20", cex = 0.9, inset = c(0.01, 0.02))
text(0, 50, "50% = even", pos = 4, offset = 0.2, col = "grey45", cex = 0.75, adj = 0)
mtext(sprintf("%d games per check-up, 1v1 to %d, all %d species, Lv %d to %d, %s backend",
              EVAL_GAMES, TARGET, length(KINDS), min(LEVELS), max(LEVELS), backend),
      side = 3, line = 0.4, cex = 0.8, col = "grey40")
dev.off()

cat(sprintf("Done in %.1f minutes: %d self-play games, %d possessions. Saved ai_rival_brain.rds, %s/training_log.csv and %s/win_rate.png\n",
            mins, games_played, poss, OUT_DIR, OUT_DIR))
