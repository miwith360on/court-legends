# ============================================================
# Court Legends  -  Mill Creek High gym in Riverside (its own module)
#
# An indoor high school gym in the open space at the bottom right of
# Riverside, between the main street and the League Office (same map
# size, nothing moved).
#
#   - Looks nothing like Riverside Gym: a honey-gold maple floor (not
#     blue), maroon walls with MILL CREEK HIGH painted across the top,
#     and packed bleachers on both sides.
#   - Loud crowd: the play-by-play has the crowd reacting to big plays.
#     It's just for show, it doesn't change any shot.
#   - Two varsity players to play, and Coach Dale on the sideline.
#   - Rain: it's indoors, so it stays open when rain closes the
#     outdoor courts.
#   - Hours: like the other gyms, 8 AM to 10 PM (living_world.R).
#   - The school name (Mill Creek High, the Millers) is a placeholder.
#     Change HS_SCHOOL and HS_TEAM below to rename it.
#
# How it plugs in: this file patches Riverside's map, adds the
# building and the inside map, wraps render_map() for the drawing and
# resolve_possession() for the crowd lines, and hsg_server() notes when
# a game starts inside. Take this file away and the space is open again.
#
# Test on your laptop:
#   options(cl_test_weather = "rain")   # outdoor courts close, the gym stays open
#   options(cl_test_clock = "23:30")    # after 10 PM the doors are shut
# ============================================================

HS_SCHOOL <- "Mill Creek High"
HS_TEAM   <- "Millers"
HS_MAP    <- "hsgym"
HS_DOOR   <- c(13, 13)                  # the door in Riverside
HS_FLOOR  <- "#e3b866"                  # honey-gold maple
HS_WALL   <- "#6b1f2c"                  # school maroon
HS_GOLD   <- "#ffd166"
HS_CROWD  <- c("#8e2b3a", "#ffd166", "#f2e6d0", "#6b1f2c", "#e3b866", "#9aa4b2")
HS_CROWD_ODDS <- 0.45                   # how often the crowd gets a line after a play

# ---- Riverside: the building goes in the open space -------------------
# I = its walls, i = its door. Only patched if the space is still open.
HS_ON_MAP <- local({
  M <- MAPS$riverside$m
  rows <- 11:13; cols <- 12:15
  if (all(M[rows, cols] == ".")) {
    M[11, cols] <- "I"
    M[12, cols] <- "I"
    M[13, cols] <- c("I", "i", "I", "I")
    MAPS$riverside$m <<- M
    TRUE
  } else FALSE
})

if (HS_ON_MAP) {
  buildings$I <- list(door = "i", roof = HS_WALL, label = HS_SCHOOL, wall = "#efe6d2")
  DOORS    <- unlist(lapply(buildings, `[[`, "door"))
  WALKABLE <- unique(c(WALKABLE, "i"))

  MAPS$riverside$exits$i <- list(to = HS_MAP, row = 12, col = 10,
                                 msg = sprintf("%s gym. Home of the %s. The bleachers are packed and the crowd is LOUD.", HS_SCHOOL, HS_TEAM))

  # ---- Inside -------------------------------------------------------
  # w  maple floor   Q  packed bleachers   t, u  varsity players   z  the coach
  HSGYM <- c(
    "ZZZZZZZZZZZZZZZZZZZZ",
    "ZQQQQQQQQQQQQQQQQQQZ",
    "ZQQQQQQQQQQQQQQQQQQZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwtwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwuwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZQQQQQQwzwwwwQQQQQQZ",
    "ZQQQQQQwwwwwwQQQQQQZ",
    "ZZZZZZZZZOOZZZZZZZZZ"
  )
  MAPS[[HS_MAP]] <- list(m = to_matrix(HSGYM), name = sprintf("%s Gym", HS_SCHOOL),
                         ground = HS_FLOOR, path = HS_FLOOR, exit = HS_GOLD, floor = HS_FLOOR,
                         courts = list(list(box = c(4, 10, 2, 19), line = HS_WALL, rim = "#f28c28")),
                         signs  = list(O = "Exit"),
                         exits  = list(O = list(to = "riverside", row = HS_DOOR[1] + 1, col = HS_DOOR[2])))

  TRAINERS$t <- list(name = "Varsity Vic", jersey = HS_WALL, bg = HS_FLOOR, dir = c(1, 0), bonus = 1,
                     kind = "Swishtail", style = "speed",
                     intro = sprintf("This is the %s home floor. Hear that crowd? They're not here for you!", HS_TEAM),
                     win = "The crowd went quiet. Respect, coach.",
                     lose = "Hear them? That's what home court sounds like.")
  TRAINERS$u <- list(name = "Captain Cam", jersey = HS_GOLD, bg = HS_FLOOR, dir = c(0, -1), bonus = 2,
                     kind = "Blazehoop", style = "shooter",
                     intro = sprintf("Team captain. Senior year. Nobody beats the %s at home. Let's go!", HS_TEAM),
                     win = "You quieted a packed house. That's not easy.",
                     lose = sprintf("%s! %s! The whole gym's chanting it!", toupper(HS_TEAM), toupper(HS_TEAM)))
  NPCS$z <- list(name = "Coach Dale", jersey = "#2c2c2a", bg = HS_FLOOR,
                 text = sprintf("Coach Dale: Welcome to %s. My guys feed off this crowd, so don't let the noise rattle you. And when it rains, we keep the doors open for the whole town.", HS_SCHOOL))
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Indoors: the gym hours apply, rain doesn't (living_world.R, court_types.R)
  if (exists("LW_GYM_MAPS"))    LW_GYM_MAPS    <- unique(c(LW_GYM_MAPS, HS_MAP))
  if (exists("CT_INDOOR_MAPS")) CT_INDOOR_MAPS <- unique(c(CT_INDOOR_MAPS, HS_MAP))
  # A Riverside home court counts in here too (character_creation.R)
  if (exists("CC_HOMES") && !is.null(CC_HOMES[["Riverside"]]))
    CC_HOMES[["Riverside"]] <- unique(c(CC_HOMES[["Riverside"]], HS_MAP))
}

# ---- Drawing ------------------------------------------------------------
hs_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

hs_draw <- function(svg, mk) {
  if (!identical(mk, HS_MAP)) return(svg)
  M <- MAPS[[HS_MAP]]$m
  svg <- gsub('fill="#4a2f1d"', sprintf('fill="%s"', HS_WALL), svg, fixed = TRUE)   # maroon walls
  bits <- character(0)
  # The paint under each rim and a center logo, in maroon
  x0 <- TS + 4; x1 <- (ncol(M) - 1) * TS - 4; ym <- (4 - 1 + 10) / 2 * TS
  bits <- c(bits,
    sprintf('<rect x="%g" y="%g" width="56" height="64" fill="%s" opacity="0.35"/>', x0, ym - 32, HS_WALL),
    sprintf('<rect x="%g" y="%g" width="56" height="64" fill="%s" opacity="0.35"/>', x1 - 56, ym - 32, HS_WALL),
    sprintf('<circle cx="%g" cy="%g" r="20" fill="%s" opacity="0.35" shape-rendering="auto"/>', ncol(M) * TS / 2, ym, HS_WALL),
    sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="13" font-family="Segoe UI, sans-serif" font-weight="800" fill="%s">MC</text>',
            ncol(M) * TS / 2, ym, HS_WALL))
  # Packed bleachers: every seat taken
  set <- which(M == "Q", arr.ind = TRUE)
  for (k in seq_len(nrow(set))) {
    i <- set[k, 1]; j <- set[k, 2]
    for (s in 0:2) {
      col <- HS_CROWD[(i * 7 + j * 3 + s) %% length(HS_CROWD) + 1]
      cx <- (j - 1) * TS + 5 + s * 9; cy <- (i - 1) * TS + 9
      bits <- c(bits, sprintf(
        '<g shape-rendering="auto"><circle cx="%g" cy="%g" r="3" fill="#5b3a29"/><rect x="%g" y="%g" width="7" height="7" rx="2" fill="%s"/></g>',
        cx + 3.5, cy, cx, cy + 3, col))
    }
  }
  # The school's name across the top wall, and the exit wall
  bits <- c(bits,
    sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="15" font-family="Segoe UI, sans-serif" font-weight="800" fill="%s" letter-spacing="3">%s</text>',
            ncol(M) * TS / 2, TS / 2, HS_GOLD, toupper(HS_SCHOOL)),
    sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="10" font-family="Segoe UI, sans-serif" font-weight="700" fill="%s">HOME OF THE %s</text>',
            4.5 * TS, (nrow(M) - 0.5) * TS, HS_GOLD, toupper(HS_TEAM)))
  hs_under(svg, paste(bits, collapse = ""))
}

if (HS_ON_MAP && !isTRUE(attr(render_map, "hs_wrapped"))) {
  hs_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- hs_base_render(mk, pos)
    tryCatch(hs_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "hs_wrapped") <- TRUE
}

# ---- The crowd ------------------------------------------------------------
hs_live <- function() {
  s <- shiny::getDefaultReactiveDomain()
  !is.null(s) && isTRUE(s$userData$hs_crowd)
}

# A crowd line for a play, or NULL. Just for show: nothing about the shot changes.
hs_crowd_line <- function(r) {
  if (runif(1) >= HS_CROWD_ODDS) return(NULL)
  pick <- function(x) x[sample.int(length(x), 1)]
  if (isTRUE(r$stolen)) return(pick(c("The bleachers shake!", "The student section is on its feet!")))
  if (identical(r$made, TRUE)) return(pick(c("The crowd ERUPTS!", "The whole gym is stomping!", "Ohhhh! The student section loses it!")))
  if (identical(r$made, FALSE) && grepl("BLOCKED", r$msg %||% "", fixed = TRUE))
    return(pick(c("Get that outta here! The crowd goes wild!", "The bleachers explode!")))
  if (identical(r$made, FALSE)) return(pick(c("Crowd: DEE-FENSE! DEE-FENSE!", "The crowd groans.")))
  NULL
}

if (HS_ON_MAP && !isTRUE(attr(resolve_possession, "hs_wrapped"))) {
  hs_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- hs_base_possession(att, def, off_move, def_move)
    if (!isTRUE(tryCatch(hs_live(), error = function(e) FALSE))) return(r)
    ln <- tryCatch(hs_crowd_line(r), error = function(e) NULL)
    if (!is.null(ln)) r$msg <- paste(r$msg, ln)
    r
  }
  attr(resolve_possession, "hs_wrapped") <- TRUE
}

# ---- Server: games inside -------------------------------------------------
# Named hsg_server (not hs_server) so horse.R's hs_server doesn't replace it.
hsg_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  if (!HS_ON_MAP) return(invisible())
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    league <- isTRUE(get0("LG_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(lg_active(rv), error = function(e) FALSE))
    on <- isTRUE(rv$stage %in% c("battle", "duo")) && identical(rv$map, HS_MAP) && !league
    session$userData$hs_crowd <- on
    if (on) {
      rain <- isTRUE(lw_call("lw_raining", FALSE, rv))
      snow <- isTRUE(lw_call("lw_snowing", FALSE, rv))   # real snow (live_weather.R)
      rv$log <- c(sprintf("%s gym: the bleachers are packed and the crowd is LOUD.", HS_SCHOOL),
                  if (snow) "Snow outside, so half of Riverside squeezed in to stay warm and watch."
                  else if (rain) "Rain outside, so half of Riverside squeezed in to watch.",
                  rv$log)
    }
  })
}
