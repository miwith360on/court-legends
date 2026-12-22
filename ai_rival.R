# ============================================================
# Court Legends  -  AI rival brain (its own module)
#
# A small neural network that learned which move to pick by playing itself
# thousands of times with the real battle rules (resolve_possession, stamina,
# types, On Fire, and-ones and every other module that wraps them). It will be
# the final boss of Champions City.
#
# What lives where:
#   ai_rival.R                       this file. Base R only, no torch. It loads
#                                    the brain and picks moves with it.
#   ai_rival_brain.rds               the trained brain: plain R numbers (weight
#                                    matrices), read with readRDS().
#   ai_rival_training/train_ai_rival.R
#                                    the training script. It needs the torch
#                                    package and runs on your laptop, never on
#                                    shinyapps.io (.rscignore leaves that folder
#                                    out of the upload).
#
# Same limits as you: the brain only sees what you can see in a battle (both
# stat lines, stamina, the score, types, the On Fire streak, whether each
# signature move is ready, and what the other side has been doing this game).
# It can only pick moves it can pay for, the same moves you have, and every
# move goes through the same resolve_possession() as yours. No stat boosts.
#
# Opt-in: nothing changes for any opponent until a CPU creature has
# cpu$brain <- TRUE. Then cpu_pick() and cpu_def_pick() ask the brain instead
# of the usual personality rules. For defense the brain needs to see who has
# the ball, so the battle passes the player in ctx$player; without it the
# usual rules pick, as before.
#
# Hook it up with this one line in app.R, next to the other load_module() lines:
#   AR_ON <- load_module("ai_rival.R") && exists("ar_pick_off")   # AI rival brain (ai_rival.R)
# Take this file away (or the .rds) and every opponent plays exactly as before.
# ============================================================

AR_FILE <- "ai_rival_brain.rds"
AR_TEMP <- 0.5   # below 1 = sharper than training, still not fully predictable

AR_OFF_ACTIONS <- c("Jumper", "Three", "Drive", "Rest", "Sig")
AR_DEF_ACTIONS <- c("Contest", "Block", "Steal", "Rest")
AR_FEATURES <- c(
  "role_off",                                  # 1 = I have the ball, 0 = I'm on D
  "my_stam", "opp_stam",                       # stamina as a share of max
  "my_tired", "opp_tired",                     # under 30 stamina (the tired penalty)
  "my_score", "opp_score", "lead",             # points as a share of the target
  "my_shoot_edge", "my_drive_edge",            # my shooting / speed vs their defense
  "opp_shoot_edge", "opp_drive_edge",          # their shooting / speed vs my defense
  "speed_gap", "reb_gap",                      # steals and offensive boards
  "type_edge", "type_gap",                     # type wheel, +1 = full 6% edge
  "my_fire", "opp_fire",                       # On Fire streak as a share of what's needed
  "my_sig", "opp_sig",                         # signature move ready (1/0)
  "my_ao", "opp_ao",                           # and-one chance on a made drive
  "read1", "read2", "read3", "read4", "read_n" # what they've been doing this game
)

`%||%` <- get0("%||%", ifnotfound = function(a, b) if (is.null(a)) b else a)

ar_load <- function(path = AR_FILE) {
  if (!file.exists(path)) return(NULL)
  b <- tryCatch(readRDS(path), error = function(e) NULL)
  if (is.null(b) || !identical(b$features, AR_FEATURES)) return(NULL)
  b
}
AR_BRAIN <- ar_load()

# ---- What the brain sees ---------------------------------------------------
ar_safe <- function(f, default, ...) {
  if (!exists(f, mode = "function")) return(default)
  tryCatch(get(f, mode = "function")(...), error = function(e) default)
}
ar_sig_ready <- function(cr) {
  s <- sig_moves[[kind_of(cr)]]
  !is.null(s) && isTRUE(sig_ready(cr)) && (cr$stamina %||% 0) >= (s$cost %||% 999)
}
ar_share <- function(read, keys) {
  tot <- sum(unlist(read %||% list()))
  if (tot < 1) return(0)
  sum(unlist(read[keys]), na.rm = TRUE) / tot
}

# role: "off" (me has the ball) or "def". ctx: list(my, opp, target, read) as
# the battle already builds it for cpu_pick() and cpu_def_pick().
ar_features <- function(me, opp, role, ctx = NULL) {
  tgt  <- ctx$target %||% 11
  my   <- ctx$my  %||% me$points  %||% 0
  them <- ctx$opp %||% opp$points %||% 0
  read <- ctx$read %||% list()
  rd <- if (role == "off") c("Contest", "Block", "Steal", "Rest") else c("Jumper", "Three", "Drive", "Sig")
  fire_need <- function(cr) ar_safe("of_need", 3, cr)
  ao <- function(cr) ar_safe("ao_chance", 0, cr)
  reb <- function(cr) ar_safe("reb_rating", (cr$defense %||% 50) + (cr$max_stamina %||% 100) / 2, cr)
  te <- ar_safe("tm_edge", 0, me, opp) / 0.06
  tg <- ar_safe("tm_edge", 0, opp, me) / 0.06
  x <- c(
    if (role == "off") 1 else 0,
    me$stamina / max(1, me$max_stamina), opp$stamina / max(1, opp$max_stamina),
    as.numeric(me$stamina < 30), as.numeric(opp$stamina < 30),
    my / tgt, them / tgt, (my - them) / tgt,
    (me$shooting - opp$defense) / 100, (me$speed - opp$defense) / 100,
    (opp$shooting - me$defense) / 100, (opp$speed - me$defense) / 100,
    (me$speed - opp$speed) / 100, (reb(me) - reb(opp)) / 100,
    te, tg,
    (me$of_streak %||% 0) / fire_need(me), (opp$of_streak %||% 0) / fire_need(opp),
    as.numeric(ar_sig_ready(me)), as.numeric(ar_sig_ready(opp)),
    ao(me) * 5, ao(opp) * 5,
    vapply(rd, function(k) ar_share(read, k), 0),
    min(sum(unlist(read)), 10) / 10
  )
  x[!is.finite(x)] <- 0
  names(x) <- AR_FEATURES
  x
}

# Which moves are allowed right now (the same buttons you'd have)
ar_mask <- function(me, role) {
  if (role == "off") {
    ok <- vapply(AR_OFF_ACTIONS, function(a) {
      if (a == "Rest") return(TRUE)
      if (a == "Sig")  return(ar_sig_ready(me))
      (me$stamina %||% 0) >= moves[[a]]$cost
    }, TRUE)
  } else {
    ok <- vapply(AR_DEF_ACTIONS, function(a) a == "Rest" || (me$stamina %||% 0) >= def_moves[[a]]$cost, TRUE)
  }
  ok
}

# ---- The network, in plain R -----------------------------------------------
# brain: list(W1, b1, W2, b2, Woff, boff, Wdef, bdef). Layers are x %*% W + b.
ar_logits <- function(brain, x, role) {
  h <- pmax(0, drop(x %*% brain$W1) + brain$b1)
  h <- pmax(0, drop(h %*% brain$W2) + brain$b2)
  if (role == "off") drop(h %*% brain$Woff) + brain$boff else drop(h %*% brain$Wdef) + brain$bdef
}
ar_probs <- function(brain, x, role, mask, temp = 1) {
  z <- ar_logits(brain, x, role) / max(temp, 0.01)
  z[!mask] <- -Inf
  w <- exp(z - max(z[mask]))
  w / sum(w)
}
ar_choose <- function(brain, me, opp, role, ctx = NULL, temp = AR_TEMP, greedy = FALSE) {
  acts <- if (role == "off") AR_OFF_ACTIONS else AR_DEF_ACTIONS
  mask <- ar_mask(me, role)
  p <- ar_probs(brain, ar_features(me, opp, role, ctx), role, mask, temp)
  if (greedy) acts[which.max(p)] else sample(acts, 1, prob = p)
}

ar_pick_off <- function(cpu, player, ctx = NULL) {
  if (is.null(AR_BRAIN)) return(NULL)
  ar_choose(AR_BRAIN, cpu, player, "off", ctx)
}
ar_pick_def <- function(cpu, player, ctx = NULL) {
  if (is.null(AR_BRAIN) || is.null(player)) return(NULL)
  ar_choose(AR_BRAIN, cpu, player, "def", ctx)
}

# ---- Opt-in wraps (each only once) ------------------------------------------
if (exists("cpu_pick", mode = "function") && !isTRUE(attr(cpu_pick, "ar_wrapped"))) {
  ar_base_pick <- cpu_pick
  cpu_pick <- function(cpu, player, ctx = NULL) {
    if (!isTRUE(cpu$brain)) return(ar_base_pick(cpu, player, ctx))
    m <- tryCatch(ar_pick_off(cpu, player, ctx), error = function(e) NULL)
    if (is.null(m)) ar_base_pick(cpu, player, ctx) else m
  }
  attr(cpu_pick, "ar_wrapped") <- TRUE
}
if (exists("cpu_def_pick", mode = "function") && !isTRUE(attr(cpu_def_pick, "ar_wrapped"))) {
  ar_base_def_pick <- cpu_def_pick
  cpu_def_pick <- function(cpu, ctx = NULL) {
    if (!isTRUE(cpu$brain)) return(ar_base_def_pick(cpu, ctx))
    d <- tryCatch(ar_pick_def(cpu, ctx$player, ctx), error = function(e) NULL)
    if (is.null(d)) ar_base_def_pick(cpu, ctx) else d
  }
  attr(cpu_def_pick, "ar_wrapped") <- TRUE
}
