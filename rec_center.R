# ============================================================
# Court Legends  -  Rookie Town Rec Center (its own module)
#
# An indoor gym in Rookie Town. It stands where the block of trees
# was, in the bottom right of town (same map size, nothing moved).
#
#   - Inside: an old wood floor with dead spots, a front desk, and
#     two regulars who'll run a game with you.
#   - Dead spots: any drive (Drive, a move that plays like Drive, or a
#     signature drive or slam) has an 8% chance to hit a dead spot. The
#     ball dies, and it's a turnover. Jumpers and threes are safe.
#     Same rule for both sides: the CPU's drives die on them too.
#   - Rain: it's indoors, so it stays open when rain closes the
#     outdoor courts.
#   - Hours: like the other gyms, 8 AM to 10 PM (living_world.R).
#   - You need a creature before you can go in.
#
# How it plugs in: this file patches Rookie Town's map, adds the
# building and the inside map, wraps render_map() for the drawing and
# resolve_possession() for the dead spots, and rc_server() notes when
# a game starts inside. Take this file away and the trees come back.
#
# Test on your laptop:
#   options(cl_test_weather = "rain")   # outdoor courts close, the rec stays open
#   options(cl_test_clock = "23:30")    # after 10 PM the doors are shut
# ============================================================

RC_DEAD_SPOT <- 0.08                      # chance a drive dies on a dead spot
RC_MAP       <- "rec"
RC_DOOR      <- c(12, 16)                 # the door in Rookie Town
RC_FLOOR     <- "#b8976a"                 # old, faded wood
RC_SPOT      <- "#7a5a38"                 # a dead spot
RC_WALL      <- "#6b7079"                 # painted cinder block
RC_LOBBY     <- "#a9a396"                 # lobby tile

# ---- Rookie Town: the building replaces the block of trees ------------
# F = its walls, r = its door. Only patched if the trees are still there.
RC_ON_MAP <- local({
  M <- MAPS$town$m
  rows <- 11:12; cols <- 14:18
  if (all(M[rows, cols] == "T")) {
    M[11, cols] <- "F"
    M[12, cols] <- c("F", "F", "r", "F", "F")
    MAPS$town$m <<- M
    TRUE
  } else FALSE
})

if (RC_ON_MAP) {
  # The sign goes on the roof (drawn below), so the door stays clear
  buildings$F <- list(door = "r", roof = "#5b6b7d", label = NULL, wall = "#d8d2c4")
  DOORS    <- unlist(lapply(buildings, `[[`, "door"))
  WALKABLE <- unique(c(WALKABLE, "r", "x"))   # x = a dead spot on the floor

  MAPS$town$exits$r <- list(to = RC_MAP, row = 12, col = 10,
                            msg = "Rookie Town Rec Center. Rain or shine, there's a game in here. Watch the dead spots on this old floor.")

  # ---- Inside -------------------------------------------------------
  # .  lobby tile   w  old wood   x  dead spot   j  front desk   a, b  regulars
  REC <- c(
    "ZZZZZZZZZZZZZZZZZZZZ",
    "Z.j................Z",
    "Z..................Z",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwxwwwwwwwwwwwZ",
    "ZwwwawwwwwwwwwwxwwwZ",
    "ZwwwwwwwwwwxwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwbwZ",
    "ZwwwwxwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwxwwwwwZ",
    "Z..................Z",
    "Z..................Z",
    "ZZZZZZZZZOOZZZZZZZZZ"
  )
  MAPS[[RC_MAP]] <- list(m = to_matrix(REC), name = "Rookie Town Rec Center",
                         ground = RC_LOBBY, path = RC_LOBBY, exit = "#c9b27a", floor = RC_FLOOR,
                         courts = list(list(box = c(4, 10, 2, 19), line = "#ece3cf", rim = "#9aa4b2")),
                         signs  = list(O = "Exit"),
                         exits  = list(O = list(to = "town", row = RC_DOOR[1] + 1, col = RC_DOOR[2])))

  TRAINERS$a <- list(name = "Pickup Pete", jersey = "#9aa4b2", bg = RC_FLOOR, dir = c(0, 1), bonus = 1,
                     kind = "Dunkadon",
                     intro = "You new? I run this floor. Careful where you put the ball down, some spots just eat it.",
                     win = "Okay, okay. You found the good boards. Come back anytime.",
                     lose = "The floor got you! Shoot over the dead spots, don't dribble through them.")
  TRAINERS$b <- list(name = "Weekend Wanda", jersey = "#3fb950", bg = RC_FLOOR, dir = c(0, -1), bonus = 1,
                     kind = "Rimrattler",
                     intro = "I've played here every Saturday for years. I know where every dead spot is. Do you?",
                     win = "Nice. Most people learn this floor the hard way.",
                     lose = "That's home cooking! I know this floor too well.")
  NPCS$j <- list(name = "Front Desk Flo", jersey = "#d4537e", bg = RC_LOBBY,
                 text = "Front Desk Flo: Welcome to the Rec Center! We're open 8 AM to 10 PM, rain or shine. When it rains out there, everybody ends up in here. Fair warning: that floor is old. Drive over a dead spot and the ball just dies.")
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Indoors: the gym hours apply, rain doesn't (living_world.R, court_types.R)
  if (exists("LW_GYM_MAPS"))    LW_GYM_MAPS    <- unique(c(LW_GYM_MAPS, RC_MAP))
  if (exists("CT_INDOOR_MAPS")) CT_INDOOR_MAPS <- unique(c(CT_INDOOR_MAPS, RC_MAP))
  # A Rookie Town home court counts in here too (character_creation.R)
  if (exists("CC_HOMES") && !is.null(CC_HOMES[["Rookie Town"]]))
    CC_HOMES[["Rookie Town"]] <- unique(c(CC_HOMES[["Rookie Town"]], RC_MAP))
}

# ---- Drawing ------------------------------------------------------------
# Put extra pieces under the court lines and the people
rc_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

rc_draw <- function(svg, mk) {
  if (identical(mk, "town")) {
    # The sign on the roof
    x <- (RC_DOOR[2] - 0.5) * TS; y <- (RC_DOOR[1] - 1.5) * TS
    return(sub("</svg>$", paste0(sprintf(
      '<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="11" font-family="Segoe UI, sans-serif" font-weight="700" fill="#f2e6d0">Rec Center</text>',
      x, y), "</svg>"), svg))
  }
  if (!identical(mk, RC_MAP)) return(svg)
  M <- MAPS[[RC_MAP]]$m
  svg <- gsub('fill="#4a2f1d"', sprintf('fill="%s"', RC_WALL), svg, fixed = TRUE)   # cinder block, not gym brick
  bits <- character(0)
  # Floorboards: thin seams across the old wood
  for (i in which(apply(M, 1, function(r) any(r %in% c("w", "x", "a", "b")))))
    bits <- c(bits, sprintf('<line x1="%d" y1="%g" x2="%d" y2="%g" stroke="#a3845a" stroke-width="1"/>',
                            TS, (i - 1) * TS + 14, (ncol(M) - 1) * TS, (i - 1) * TS + 14))
  # Dead spots: a dark, warped patch with a crack
  idx <- which(M == "x", arr.ind = TRUE)
  for (k in seq_len(nrow(idx))) {
    cx <- (idx[k, 2] - 0.5) * TS; cy <- (idx[k, 1] - 0.5) * TS
    bits <- c(bits, sprintf(paste0(
      '<rect x="%g" y="%g" width="%d" height="%d" fill="%s"/>',
      '<g shape-rendering="auto"><ellipse cx="%g" cy="%g" rx="11" ry="8" fill="%s" opacity="0.75"/>',
      '<path d="M%g %g l5 3 l4 -2 l5 4" fill="none" stroke="#4a331d" stroke-width="1.3"/></g>'),
      cx - TS / 2, cy - TS / 2, TS, TS, RC_FLOOR, cx, cy, RC_SPOT, cx - 7, cy - 2))
  }
  # Name on the back wall
  bits <- c(bits, sprintf(
    '<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="12" font-family="Segoe UI, sans-serif" font-weight="700" fill="#f2e6d0" letter-spacing="2">ROOKIE TOWN REC CENTER</text>',
    ncol(M) * TS / 2, TS / 2))
  rc_under(svg, paste(bits, collapse = ""))
}

if (RC_ON_MAP && !isTRUE(attr(render_map, "rc_wrapped"))) {
  rc_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- rc_base_render(mk, pos)
    tryCatch(rc_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "rc_wrapped") <- TRUE
}

# ---- Dead spots --------------------------------------------------------
# Is this game being played on the rec center floor? (set by rc_server)
rc_live <- function() {
  s <- shiny::getDefaultReactiveDomain()
  !is.null(s) && isTRUE(s$userData$rc_floor)
}

# Is this offensive move a drive?
rc_is_drive <- function(att, off_move) {
  if (identical(off_move, "Sig")) {
    sg <- sig_moves[[kind_of(att)]]
    return(!is.null(sg) && !identical(sg$stat, "shooting"))
  }
  identical(lo_call("lo_like", off_move, off_move), "Drive")
}

# The move's stamina cost (for the half you lose on a turnover)
rc_cost <- function(att, off_move) {
  m <- if (identical(off_move, "Sig")) sig_moves[[kind_of(att)]] else
       lo_call("lo_move", NULL, off_move) %||% moves[[off_move]]
  m$cost %||% 20
}

if (RC_ON_MAP && !isTRUE(attr(resolve_possession, "rc_wrapped"))) {
  rc_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    hit <- tryCatch(rc_live() && rc_is_drive(att, off_move) &&
                      att$stamina >= rc_cost(att, off_move) && runif(1) < RC_DEAD_SPOT,
                    error = function(e) FALSE)
    if (!isTRUE(hit)) return(rc_base_possession(att, def, off_move, def_move))
    att$stamina <- att$stamina - ceiling(rc_cost(att, off_move) / 2)
    att$chill <- NULL   # a Cold Front only lasts one trip
    list(made = NA, stolen = FALSE, oreb = FALSE, contact = FALSE, def_move = "Dead spot",
         att = att, def = def,
         msg = sprintf("%s puts it on the floor... and the ball dies on a DEAD SPOT! Turnover.", att$name))
  }
  attr(resolve_possession, "rc_wrapped") <- TRUE
}

# ---- Server: games inside, and the door ----------------------------------
rc_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  if (!RC_ON_MAP) return(invisible())

  observeEvent(rv$stage, {
    if (is.null(session)) return()
    league <- isTRUE(get0("LG_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(lg_active(rv), error = function(e) FALSE))
    on <- isTRUE(rv$stage %in% c("battle", "duo")) && identical(rv$map, RC_MAP) && !league
    session$userData$rc_floor <- on
    if (on) {
      rain <- isTRUE(lw_call("lw_raining", FALSE, rv))
      snow <- isTRUE(lw_call("lw_snowing", FALSE, rv))   # real snow (live_weather.R)
      rv$log <- c(sprintf("Rec Center floor: drives can hit a dead spot and lose the ball (%.0f%%), for both sides.", RC_DEAD_SPOT * 100),
                  if (snow) "It's snowing outside, so the whole town is in here warming up and watching."
                  else if (rain) "It's pouring outside, so the whole town is in here watching.",
                  rv$log)
    }
  })

  # No creature yet: the front desk sends you back out
  observeEvent(rv$map, {
    if (identical(rv$map, RC_MAP) && is.null(rv$player)) {
      rv$map <- "town"
      rv$pos <- c(RC_DOOR[1] + 1, RC_DOOR[2])
      rv$dialog <- "Front Desk Flo: Sorry, hon, you need a creature to play in here. Professor Hoops is in the coach lab."
      rv$dlg_action <- NULL
    }
  })
}
