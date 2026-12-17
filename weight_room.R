# ============================================================
# Court Legends  -  Weight room: strength and weight (its own module)
#
# Two new things every creature has:
#   Strength  finishing through contact and boxing out. No cap, like every stat.
#   Weight    body weight in lbs. Not "more is better": heavier creatures
#             hold their ground on the boards, lighter ones are quicker
#             hands and harder to strip.
#
# Where they matter in a battle (app.R calls these through wr_call):
#   Drives, drive-style learned moves, Posterizer and Putback Slam:
#       shot chance + (your strength - their strength) / 400
#   Rebounds and boxing out:
#       rebound rating + strength / 4 + (weight - 210) / 4
#   Steals:
#       every 6 lbs over the other creature counts like 1 point of speed
#       against you (heavier ball handlers get stripped more, heavier
#       defenders steal less)
#
# How they grow:
#   Strength = species start + 1 per level + 4 per evolution + practice
#              (Strength drill: 10 practice; games: drives, slams and
#              rebounds add about 2 to 6, so drills stay the faster way)
#   Weight   = species start + 10 lbs per evolution + bulking or slimming
#   Both are worked out from those parts, so saves from before this file
#   load with the right numbers and nothing has to be stored up front.
#
# Coach lab drills added here (one drill each, same bank as the others):
#   Strength drill  strength practice, turned into +1s by train_need like any stat
#   Bulk up         +5 lbs
#   Slim down       -5 lbs
#
# The AI: CPU creatures use the same formulas. To match how they get +2 per
# level on the other stats (instead of +1 and practice), they get one extra
# strength per level. They never bulk or slim.
#
# app.R sources this file inside tryCatch. If it breaks or is missing, every
# hook returns its default and battles play exactly as before.
# ============================================================

# Starting strength and weight for each species (Claude's picks, easy to change)
WR_BASE <- list(
  Blazehoop  = list(strength = 60, weight = 200),
  Dunkadon   = list(strength = 70, weight = 245),
  Swishtail  = list(strength = 55, weight = 180),
  Rimrattler = list(strength = 65, weight = 215),
  Glasshog   = list(strength = 72, weight = 255),
  Zoomander  = list(strength = 55, weight = 175)
)
WR_DEFAULT  <- list(strength = 60, weight = 210)
WR_MID_W    <- 210            # weight that counts as average
WR_EVO_STR  <- 4              # strength per evolution stage
WR_EVO_LBS  <- 10             # lbs per evolution stage
WR_STEP_LBS <- 5              # lbs per Bulk up / Slim down
WR_MIN_LBS  <- 150            # weight range (a body, not a stat cap)
WR_MAX_LBS  <- 320

wr_num <- function(x, d = 0) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1 || is.na(x)) d else x
}
wr_base <- function(cr) WR_BASE[[as.character(kind_of(cr) %||% "")[1]]] %||% WR_DEFAULT
wr_stage <- function(cr) {
  s <- if (exists("evo_stage", mode = "function")) tryCatch(evo_stage(cr), error = function(e) 0L) else 0L
  wr_num(s)
}

wr_strength <- function(cr) {
  round(wr_num(wr_base(cr)$strength, 60) + max(0, wr_num(cr$level, 1) - 1) +
          WR_EVO_STR * wr_stage(cr) + wr_num(cr$str_pts))
}
wr_weight <- function(cr) {
  w <- wr_num(wr_base(cr)$weight, WR_MID_W) + WR_EVO_LBS * wr_stage(cr) + wr_num(cr$wt_adj)
  round(max(WR_MIN_LBS, min(WR_MAX_LBS, w)))
}

# ---- Battle hooks (called from app.R) -----------------------------
# Contact finishes: Drive, anything that plays like a Drive, and the slams
wr_contact <- function(off_key, is_sig, sig) {
  if (isTRUE(is_sig)) identical(sig$effect, "drain") else identical(off_key, "Drive")
}
WR_SHOT_DIV  <- 600    # strength gap on a contact finish, divided by this
WR_QUICK_DIV <- 1500   # lbs over average slow your first step on a drive (lighter is quicker)
WR_REB_STR   <- 8      # rebound rating + strength / this
WR_REB_LBS   <- 8      # rebound rating + (weight - 210) / this
wr_shot_mod <- function(att, def, off_key, is_sig, sig) {
  if (!wr_contact(off_key, is_sig, sig)) return(0)
  power <- (wr_strength(att) - wr_strength(def)) / WR_SHOT_DIV
  quick <- if (identical(sig$effect, "drain")) 0 else -(wr_weight(att) - WR_MID_W) / WR_QUICK_DIV   # slams don't need a first step
  power + quick
}
wr_reb <- function(cr) wr_strength(cr) / WR_REB_STR + (wr_weight(cr) - WR_MID_W) / WR_REB_LBS
wr_steal_mod <- function(att, def) ((wr_weight(att) - wr_weight(def)) / 6) / 300

# CPU creatures: one extra strength per level, like their +2 on the other stats
wr_cpu <- function(cpu) {
  cpu$str_pts <- max(0, wr_num(cpu$level, 1) - 1)
  cpu
}

# ---- Drills ---------------------------------------------------------
WR_DRILLS <- list(
  strength = list(label = "Strength drill", side = "weights",
                  practice = list(strength = 10),
                  desc = "Squats and sled pushes. Strength practice: finish through contact and box out."),
  bulk     = list(label = "Bulk up", side = "weights",
                  practice = list(weight = WR_STEP_LBS),
                  desc = sprintf("Eat big and lift. +%d lbs: better on the boards, a little easier to strip.", WR_STEP_LBS)),
  slim     = list(label = "Slim down", side = "weights",
                  practice = list(weight = -WR_STEP_LBS),
                  desc = sprintf("Cardio and lean meals. -%d lbs: quicker hands, less to box out with.", WR_STEP_LBS))
)
if (exists("CD_DRILLS")) CD_DRILLS <- c(CD_DRILLS[setdiff(names(CD_DRILLS), names(WR_DRILLS))], WR_DRILLS)
if (exists("CD_SIDES")) CD_SIDES <- c(CD_SIDES, weights = "Weight room")

# Strength practice into +1s, same rule as every other stat (train_need).
# Used by the drills and by finish_battle() in app.R after every game.
wr_convert <- function(cr) {
  lines <- character(0)
  cr$train <- cr$train %||% list()
  cr$train$strength <- wr_num(cr$train$strength)
  while (cr$train$strength >= train_need(wr_strength(cr))) {
    cr$train$strength <- cr$train$strength - train_need(wr_strength(cr))
    cr$str_pts <- wr_num(cr$str_pts) + 1
    lines <- c(lines, sprintf("Practice paid off: strength +1 (now %d)", wr_strength(cr)))
  }
  list(cr = cr, lines = lines)
}

# Strength practice from playing. Slower than the Strength drill (10 a drill):
#   your drive or slam that goes in         +1
#   your offensive rebound                  +1
#   a defensive board after their miss     +1 (boxing out)
# A game usually gives about 2 to 6. CPU creatures are built fresh each battle, so
# their extra strength per level (wr_cpu) stands in for this.
WR_PLAY <- list(contact = 1, oreb = 1, dreb = 1)
wr_play <- function(cr, r, side) {
  add <- 0
  if (identical(side, "off")) {
    if (isTRUE(r$contact) && isTRUE(r$made)) add <- add + WR_PLAY$contact   # finished through contact
    if (isTRUE(r$oreb)) add <- add + WR_PLAY$oreb
  } else if (identical(side, "def")) {
    if (!is.na(r$made %||% NA) && !isTRUE(r$made) && !isTRUE(r$oreb)) add <- add + WR_PLAY$dreb
  }
  if (add > 0) {
    cr$train <- cr$train %||% list()
    cr$train$strength <- wr_num(cr$train$strength) + add
  }
  cr
}

# Turn a drill's strength practice and weight change into results.
# coach_drills.R calls this from cd_apply. Returns list(cr, lines).
wr_drill_apply <- function(cr, practice) {
  lines <- character(0)
  if (!is.null(practice$strength)) {
    cr$train <- cr$train %||% list()
    cr$train$strength <- wr_num(cr$train$strength) + practice$strength
    w <- wr_convert(cr); cr <- w$cr; lines <- c(lines, w$lines)
  }
  if (!is.null(practice$weight)) {
    before <- wr_weight(cr)
    cr$wt_adj <- wr_num(cr$wt_adj) + practice$weight
    # Keep the adjustment inside the range, so a later evolution still adds its lbs
    raw <- wr_num(wr_base(cr)$weight, WR_MID_W) + WR_EVO_LBS * wr_stage(cr)
    cr$wt_adj <- max(WR_MIN_LBS - raw, min(WR_MAX_LBS - raw, cr$wt_adj))
    after <- wr_weight(cr)
    lines <- c(lines, if (after == before)
      sprintf("%s is already at %d lbs, the %s it can go.", cr$name, after,
              if (practice$weight > 0) "most" else "least")
    else sprintf("%s now weighs %d lbs (%+d).", cr$name, after, after - before))
  }
  list(cr = cr, lines = lines)
}

# ---- What the screens show -------------------------------------------
wr_stat_text <- function(cr) sprintf(" | STR %d | %d lbs", wr_strength(cr), wr_weight(cr))
wr_coach_line <- function(cr) {
  sprintf("%s: strength %d (practice %d / %d to next +1), weight %d lbs.",
          cr$name, wr_strength(cr), round(wr_num(cr$train$strength)), train_need(wr_strength(cr)), wr_weight(cr))
}
wr_hub_rows <- function(p) {
  tagList(
    stat_row("Strength", wr_strength(p), wr_num(p$train$strength), train_need(wr_strength(p))),
    div(class = "stat-row",
        div(class = "stat-top", span("Weight"), strong(sprintf("%d lbs", wr_weight(p)))),
        div(class = "stat-sub", "Bulk up or slim down in the coach lab weight room")))
}
# The Player Stats screen (in app.R) shows these too
if (exists("ST_ATTRS")) {
  ST_ATTRS <- c(Filter(function(a) !(a$key %in% c("strength", "weight")), ST_ATTRS), list(
    list(key = "strength", label = "Strength", train = "strength", color = "#e5534b",
         get = wr_strength),
    list(key = "weight", label = "Weight (lbs)", train = "none", color = "#9aa4b2",
         get = wr_weight, no_train = TRUE, scale = WR_MAX_LBS)))
}
