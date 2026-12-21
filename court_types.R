# ============================================================
# Court Legends  -  Court types (its own module)
#
# Where you play changes how shots fall. Every game is on one of three courts:
#
#   Hardwood     the gyms, league games, and any outdoor game the rain moved
#                indoors. Clean floor, true rims:
#                  jumpers +2%, threes +2%, drives even.
#   Blacktop     outdoor courts, routes and town in dry weather. Rough and fast:
#                  drives +3%, jumpers even, threes -2%.
#   Rainy park   outdoors while it's raining (living_world.R). Wet ball, slick
#                ground: threes -6%, jumpers -3%, drives +4%.
#
# A three is any shot worth 3 or more (Three, Step-Back Three, Bank Shot, Deep
# Three). A drive is anything that isn't a jump shot (Drive, slams, Blur Step).
#
# Same rule for everyone: the CPU's shots get the same court, and its shot
# picking sees the same numbers you do. One flat edge per shot, no stacking.
# The court shows at tip-off in the play-by-play.
#
# How it plugs in: this file wraps make_chance() from app.R, and ct_server()
# picks the court when a battle or 2v2 starts. It reads the rain from
# living_world.R; without it, outdoor games are always Blacktop. Take this
# file away and every court plays the same again.
# ============================================================

CT_COURTS <- list(
  hardwood = list(name = "Hardwood",   three = 0.02,  jumper = 0.02,  inside = 0,
                  desc = "clean floor, true rims: jumpers +2%, threes +2%"),
  blacktop = list(name = "Blacktop",   three = -0.02, jumper = 0,     inside = 0.03,
                  desc = "rough and fast: drives +3%, threes -2%"),
  rain     = list(name = "Rainy park", three = -0.06, jumper = -0.03, inside = 0.04,
                  desc = "wet ball, slick ground: threes -6%, jumpers -3%, drives +4%")
)
CT_INDOOR_MAPS <- c("gym", "gym2")

ct_shot_kind <- function(move) {
  if ((move$pts %||% 0) >= 3) "three" else if (identical(move$stat, "shooting")) "jumper" else "inside"
}

# The court for the battle that's starting
ct_pick <- function(rv) {
  if (isTRUE(get0("LG_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(lg_active(rv), error = function(e) FALSE))) return("hardwood")
  if (isTRUE(rv$map %in% CT_INDOOR_MAPS)) return("hardwood")
  if (isTRUE(lw_call("lw_raining", FALSE, rv))) {
    # Rain closed the outdoor court, so the game moved indoors (living_world.R)
    if (isTRUE(lw_call("lw_on_outdoor_court", FALSE, rv, rv$opponent_id, rv$opponent))) return("hardwood")
    return("rain")
  }
  "blacktop"
}

# The court of the game being played in this session, or NULL
ct_now <- function() {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s)) return(NULL)
  k <- s$userData$ct_court
  if (is.character(k) && length(k) == 1 && k %in% names(CT_COURTS)) k else NULL
}

ct_mod <- function(move) {
  k <- ct_now()
  if (is.null(k) || is.null(move$stat) || is.na(move$stat)) return(0)
  CT_COURTS[[k]][[ct_shot_kind(move)]] %||% 0
}

ct_line <- function(k) {
  ct <- CT_COURTS[[k]]
  sprintf("Court: %s (%s).", ct$name, ct$desc)
}

# ---- Wrap (only once) --------------------------------------------------------
if (!isTRUE(attr(make_chance, "ct_wrapped"))) {
  ct_base_chance <- make_chance
  make_chance <- function(attacker, defender, move) {
    ct_base_chance(attacker, defender, move) + tryCatch(ct_mod(move), error = function(e) 0)
  }
  attr(make_chance, "ct_wrapped") <- TRUE
}

# ---- Picking the court when a game starts --------------------------------------
ct_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    if (!(rv$stage %in% c("battle", "duo"))) { session$userData$ct_court <- NULL; return() }
    k <- tryCatch(ct_pick(rv), error = function(e) "blacktop")
    session$userData$ct_court <- k
    rv$log <- c(ct_line(k), rv$log)
  })
}
