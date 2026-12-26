# ============================================================
# Court Legends  -  Route 4: the road to Champions City (its own module)
#
# The hardest route in the game. Walk out of Route 3's bottom exit (past
# Bait Shop Bea's stand) and you reach the Route 4 Checkpoint.
#
#   - The checkpoint gate: a small gatehouse at the start of the road.
#     Checkpoint Guard Gus only lifts the gate for coaches who have BOTH
#     badges, the Shooting Badge (Splash, Blacktop Gym) and the Speed Badge
#     (Blur, Riverside Gym). Without both, the gate stays down and Gus
#     tells you how many you have. The gate is at the start on purpose, so
#     nobody wanders into Lv 20 to 30 grass by accident.
#   - Wild creatures, Lv 20 to 30. Your level decides where in 20 to 30
#     they land (your level, or 20 if you're lower, plus 0 to 3, and never
#     past 30). Past Lv 10 and Lv 25 the CPU evolves by the same rule as you
#     (evolutions.R), so out here they show up evolved: second forms from
#     Lv 20, and full third forms from Lv 25.
#     Who lives here keeps real-life hours (living_world.R): in the daytime
#     Swatodile, Roodunk, Dunkadon and Rimrattler, Chargeback only at dawn
#     and dusk (new_creatures.R), and at night (8 PM to 6 AM) Glasshog,
#     Zoomander and Nightswipe.
#   - Veteran trainers: three of them along the switchback road (Veteran
#     Vera, Iron Ike and Captain Cass). Walk into their line of sight and
#     they call you out. First to 15, and their creatures are never below
#     Lv 22 (or your level + 3, whichever is higher).
#   - The bottom exit is Champions City, still being built.
#
# Same rules for everyone: veterans and wild creatures use the same moves,
# stamina, types and evolution rule as you. They're just higher level.
# No stat cap, no difficulty setting.
#
# How it plugs in: this file adds the r4gate (checkpoint) and route4 maps
# and points Route 3's bottom exit at the checkpoint. It wraps make_cpu()
# (wild levels and the veterans' floor), render_map() (the checkpoint walls
# and sign), and these helpers from other modules: lw_wild_kind(),
# lw_closed_line() and lw_map_svg() from living_world.R, rt_talk_at() from
# roaming_trainers.R (Gus's badge count). r4_server() marks a veteran
# battle and adds the line when you walk onto the road at night.
# Take this file away and Route 3's bottom exit is "still being built" again.
#
# Needs: route3.R (Route 4 starts at Route 3's bottom exit; without it this
# file does nothing) and living_world.R (the gate check, night and rain).
# new_creatures.R adds Swatodile, Roodunk, Chargeback and Nightswipe to the
# grass; without it the grass has the original creatures that live here.
# roaming_trainers.R lets Gus count your badges when you talk to him;
# without it he says his general line.
#
# Test on your laptop:
#   options(cl_test_clock = "23:30")    # night: Glasshog, Zoomander, Nightswipe
#   options(cl_test_clock = "14:00")    # day: Swatodile, Roodunk, Dunkadon, Rimrattler
#   options(cl_test_clock = "19:00")    # dusk: Chargeback joins the day crowd
#   options(cl_test_clock = NULL, cl_test_weather = NULL)   # back to real time
# ============================================================

R4_MAP    <- "route4"
R4_GATE   <- "r4gate"
R4_NAME   <- "Route 4"
R4_LEVELS <- c(20, 30)                                    # wild creature levels
R4_KINDS  <- c("Swatodile", "Roodunk", "Dunkadon", "Rimrattler", "Chargeback",   # daytime (Chargeback dawn and dusk)
               "Glasshog", "Zoomander", "Nightswipe")                            # night
R4_BADGES <- c("Shooting Badge", "Speed Badge")           # both, to pass the checkpoint
R4_VET_FLOOR <- 22                                        # veterans' creatures are never below this level
R4_VETS   <- c("*", "+", "?")                             # Veteran Vera, Iron Ike, Captain Cass
R4_GUARD  <- "$"                                          # Checkpoint Guard Gus
R4_BAR    <- "^"                                          # the gate itself (an exit onto Route 4)

# ---- The maps ------------------------------------------------------------
# The checkpoint gatehouse: in from Route 3 at the top, the gate at the bottom.
# Z walls   w floor   O back to Route 3   ^ the gate   $ Gus
R4GATE <- c(
  "ZZZZZZZZZOOZZZZZZZZZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zwwwwwwwwwwww$wwwwwZ",
  "ZZZZZZZZZ^^ZZZZZZZZZ"
)
# The road: a switchback up the ridge. Q is rock, g tall grass.
# *  Veteran Vera    +  Iron Ike    ?  Captain Cass    B  Champions City (not open yet)
ROUTE4 <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "TQQQQQ...##...QQQQQT",
  "TQQQ.....##.......QT",
  "Tggg.....##*....gggT",
  "Tggg.....##.....gggT",
  "Tggg.....#######gggT",
  "TQQ......#######gggT",
  "TQQQ.ggg......##QQQT",
  "T....ggg.....+##.QQT",
  "T....ggg......##...T",
  "T....ggg......##.ggT",
  "TQ.......#######.ggT",
  "TQQ......#######.ggT",
  "Tggg?....##.....QQQT",
  "Tggg.....##.....QQQT",
  "TTTTTTTTTBBTTTTTTTTT"
)

R4_ON_MAP <- local({
  !is.null(MAPS$route3) && is.null(MAPS[[R4_MAP]]) && is.null(MAPS[[R4_GATE]]) &&
    exists("lw_closed_line", mode = "function") &&
    all(nchar(ROUTE4) == 20) && all(nchar(R4GATE) == 20) &&
    !any(c(R4_VETS, R4_GUARD, R4_BAR) %in%
         c(names(TRAINERS), names(NPCS), names(buildings), DOORS, WALKABLE))
})

if (R4_ON_MAP) {
  WALKABLE <- unique(c(WALKABLE, R4_BAR))

  MAPS[[R4_GATE]] <- list(m = to_matrix(R4GATE), name = "Route 4 Checkpoint",
                          ground = "#c9cdd3", path = "#c9cdd3", exit = "#5b616b", floor = "#c9cdd3",
                          courts = list(),
                          signs  = setNames(list("Route 3", "Route 4"), c("O", R4_BAR)),
                          exits  = setNames(list(
                            list(to = R3_MAP %||% "route3", row = 15),
                            list(to = R4_MAP, row = 2,
                                 msg = "Route 4. The road to Champions City. Veteran trainers and Lv 20 to 30 creatures live up here. Good luck, coach.")),
                            c("O", R4_BAR)))
  MAPS[[R4_MAP]] <- list(m = to_matrix(ROUTE4), name = R4_NAME, wild_bonus = 4,
                         ground = "#9cc48a", path = "#d9c9a0", exit = "#c9b27a",
                         courts = list(),
                         signs  = list(U = "Checkpoint", B = "Champions City"),
                         exits  = list(U = list(to = R4_GATE, row = 7),
                                       B = list(blocked = "Champions City is just past the ridge, but the road is closed until the arena opens. Come back soon!")))

  # Route 3's bottom exit: the checkpoint
  MAPS$route3$exits$B <- list(to = R4_GATE, row = 2,
                              msg = "Route 4 Checkpoint. Checkpoint Guard Gus only opens the gate for coaches with both badges.")
  if (!is.null(MAPS$route3$signs)) MAPS$route3$signs$B <- "Route 4"

  # People
  TRAINERS[["*"]] <- list(name = "Veteran Vera", jersey = "#8a5a9e", bg = MAPS[[R4_MAP]]$ground, dir = c(0, -1), bonus = 3,
                          kind = "Rimrattler", style = "shooter", target = 15,
                          intro = "Fifteen years on this road and I still love a good game. First to 15, rookie. Let's see if those badges are real.",
                          win = "The badges are real, alright. Ike's up the road, and he doesn't get tired.",
                          lose = "That's experience, coach. The grass up here will teach you if you let it.")
  TRAINERS[["+"]] <- list(name = "Iron Ike", jersey = "#5b616b", bg = MAPS[[R4_MAP]]$ground, dir = c(0, 1), bonus = 3,
                          kind = "Dunkadon", target = 15,
                          intro = "They call me Iron Ike. I've played every court between here and Rookie Town. First to 15, and I never sit down.",
                          win = "You outlasted the iron man. Cass runs the last stretch. Nobody gets to Champions City without going through Cass.",
                          lose = "Iron doesn't bend. Save your stamina for the end of the game.")
  TRAINERS[["?"]] <- list(name = "Captain Cass", jersey = "#c0503a", bg = MAPS[[R4_MAP]]$ground, dir = c(0, 1), bonus = 3,
                          kind = "Roodunk", style = "speed", target = 15,
                          intro = "Captain Cass. I've captained more teams than you've played games. Last test before Champions City. First to 15!",
                          win = "That's a captain's game. Champions City is right past the ridge. Go get that third badge.",
                          lose = "Not yet, coach. Champions City doesn't wait for anybody, and neither do I.")
  NPCS[[R4_GUARD]] <- list(name = "Checkpoint Guard Gus", jersey = "#2c4a6e", bg = MAPS[[R4_GATE]]$floor,
                           text = "Checkpoint Guard Gus: This is the road to Champions City. I only open the gate for coaches with both badges, the Shooting Badge and the Speed Badge.")
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Tess points the way now that the road is open
  if (!is.null(TRAINERS[["!"]]))
    TRAINERS[["!"]]$win <- "Toll Bridge Tess: Toll paid. The bridge is yours. The Route 4 Checkpoint is past Bea's stand. Bring both badges."

  # The road is outdoors (night and rain). The checkpoint is indoors and never closes.
  if (exists("LW_OUTDOORS")) LW_OUTDOORS <- unique(c(LW_OUTDOORS, R4_MAP))
}

# ---- Badges and the gate ---------------------------------------------------
r4_badge_count <- function(p) sum(R4_BADGES %in% (p$badges %||% character(0)))
r4_has_badges  <- function(p) !is.null(p) && r4_badge_count(p) == length(R4_BADGES)

r4_gate_line <- function(p) {
  n <- r4_badge_count(p)
  missing <- R4_BADGES[!(R4_BADGES %in% (p$badges %||% character(0)))]
  sprintf("Checkpoint Guard Gus: Hold up. The gate stays down without both badges. You've got %d of %d. Still need: %s.",
          n, length(R4_BADGES), paste(missing, collapse = " and "))
}

# The gate: step_event() asks lw_closed_line() before every exit, so the gate
# check rides on it. Without both badges you stay put and Gus tells you why.
if (R4_ON_MAP && !isTRUE(attr(lw_closed_line, "r4_wrapped"))) {
  r4_base_closed_line <- lw_closed_line
  lw_closed_line <- function(rv, to) {
    gate <- tryCatch(identical(rv$map, R4_GATE) && identical(to, R4_MAP) && !r4_has_badges(rv$player),
                     error = function(e) FALSE)
    if (isTRUE(gate)) return(r4_gate_line(rv$player))
    r4_base_closed_line(rv, to)
  }
  attr(lw_closed_line, "r4_wrapped") <- TRUE
}

# Gus counts your badges when you talk to him (rides on roaming_trainers.R)
r4_guard_pos <- function() {
  idx <- which(MAPS[[R4_GATE]]$m == R4_GUARD, arr.ind = TRUE)
  if (nrow(idx)) c(idx[1, 1], idx[1, 2]) else c(NA, NA)
}
r4_guard_talk <- function(rv, say) {
  p <- rv$player
  if (r4_has_badges(p)) {
    say("Checkpoint Guard Gus: Shooting Badge, Speed Badge. You're cleared, coach. The gate's open. Up there it's veterans and Lv 20 to 30 creatures, so heal up first.")
  } else say(r4_gate_line(p))
}

if (R4_ON_MAP && exists("rt_talk_at", mode = "function") && !isTRUE(attr(rt_talk_at, "r4_wrapped"))) {
  r4_base_talk_at <- rt_talk_at
  rt_talk_at <- function(rv, pos, say) {
    if (!is.null(rv$player) && identical(rv$map, R4_GATE)) {
      handled <- tryCatch({
        if (all(pos == r4_guard_pos())) { r4_guard_talk(rv, say); TRUE } else FALSE
      }, error = function(e) FALSE)
      if (isTRUE(handled)) return(TRUE)
    }
    r4_base_talk_at(rv, pos, say)
  }
  attr(rt_talk_at, "r4_wrapped") <- TRUE
}

# ---- Wild creatures, Lv 20 to 30 ------------------------------------------
r4_here  <- function(rv) R4_ON_MAP && identical(rv$map, R4_MAP)
r4_night <- function(rv) isTRUE(lw_call("lw_is_night", FALSE, rv))

# Who's awake here right now: this route's creatures, by living_world.R's hours
r4_kinds <- function(rv) {
  awake <- if (exists("lw_awake_kinds", mode = "function")) lw_awake_kinds(rv) else names(species)
  intersect(R4_KINDS[R4_KINDS %in% names(species)], awake)
}

if (R4_ON_MAP && exists("lw_wild_kind", mode = "function") && !isTRUE(attr(lw_wild_kind, "r4_wrapped"))) {
  r4_base_wild_kind <- lw_wild_kind
  lw_wild_kind <- function(rv) {
    if (!isTRUE(tryCatch(r4_here(rv), error = function(e) FALSE))) return(r4_base_wild_kind(rv))
    k <- tryCatch(r4_kinds(rv), error = function(e) character(0))
    if (!length(k)) return(r4_base_wild_kind(rv))
    pick <- k[sample.int(length(k), 1)]
    s <- shiny::getDefaultReactiveDomain()
    if (!is.null(s)) s$userData$r4_wild <- list(kind = pick, at = Sys.time(), level = rv$player$level %||% 1)
    pick
  }
  attr(lw_wild_kind, "r4_wrapped") <- TRUE
}

# Your level (or 20 if you're lower) plus 0 to 3, kept in 20 to 30
r4_wild_level <- function(base) {
  lv <- max(R4_LEVELS[1], base) + sample(0:3, 1)
  max(R4_LEVELS[1], min(R4_LEVELS[2], lv))
}

# A veteran's creature: never below Lv 22
r4_vet_level <- function(level) max(R4_VET_FLOOR, level)

r4_fresh <- function(x) !is.null(x) && as.numeric(difftime(Sys.time(), x$at, units = "secs")) < 5

if (R4_ON_MAP && !isTRUE(attr(make_cpu, "r4_wrapped"))) {
  r4_base_make_cpu <- make_cpu
  make_cpu <- function(level, kind = NULL, ...) {
    k <- kind
    s <- shiny::getDefaultReactiveDomain()
    if (!is.null(s)) {
      w <- s$userData$r4_wild
      v <- s$userData$r4_vet
      if (r4_fresh(w) && identical(w$kind, k)) {
        s$userData$r4_wild <- NULL
        level <- r4_wild_level(w$level)
      } else if (r4_fresh(v) && identical(TRAINERS[[v$id]]$kind, k)) {
        s$userData$r4_vet <- NULL
        level <- r4_vet_level(level)
      }
    }
    r4_base_make_cpu(level, kind = k, ...)
  }
  attr(make_cpu, "r4_wrapped") <- TRUE
}

# ---- Drawing ---------------------------------------------------------------
r4_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

# The gate arm across the two gate tiles: down (red and white) or up (open)
r4_gate_svg <- function(open) {
  idx <- which(MAPS[[R4_GATE]]$m == R4_BAR, arr.ind = TRUE)
  if (!nrow(idx)) return("")
  i <- idx[1, 1]; c0 <- min(idx[, 2]); c1 <- max(idx[, 2])
  x0 <- (c0 - 1) * TS; x1 <- c1 * TS; y <- (i - 1) * TS
  post <- sprintf('<rect x="%g" y="%g" width="6" height="%d" fill="#3a3f47"/>', x0 - 6, y, TS)
  arm <- if (open) {
    sprintf('<rect x="%g" y="%g" width="6" height="%d" fill="#e24b4a"/><rect x="%g" y="%g" width="6" height="6" fill="#ffffff"/>',
            x0, y - TS + 4, TS, x0, y - TS + 12)
  } else {
    stripes <- vapply(seq(0, (c1 - c0 + 1) * TS - 8, by = 8), function(dx)
      sprintf('<rect x="%g" y="%g" width="8" height="6" fill="%s"/>', x0 + dx, y + TS - 8,
              if ((dx / 8) %% 2) "#ffffff" else "#e24b4a"), character(1))
    paste(stripes, collapse = "")
  }
  sprintf('<g shape-rendering="auto" pointer-events="none">%s%s</g>', post, arm)
}

r4_draw <- function(svg, mk) {
  if (identical(mk, R4_GATE)) {
    svg <- gsub('fill="#4a2f1d"', 'fill="#3a4250"', svg, fixed = TRUE)   # slate walls
    M <- MAPS[[R4_GATE]]$m
    # The gate tiles: a darker strip, so you can see where the road goes
    idx <- which(M == R4_BAR, arr.ind = TRUE)
    lane <- paste(vapply(seq_len(nrow(idx)), function(k)
      sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s"/>', (idx[k, 2] - 1) * TS, (idx[k, 1] - 1) * TS, TS, TS,
              MAPS[[R4_GATE]]$exit), character(1)), collapse = "")
    # The name on the top wall, left of the door to Route 3
    txt <- sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="11" font-family="Segoe UI, sans-serif" font-weight="800" fill="#f2e6d0" letter-spacing="2">ROUTE 4 CHECKPOINT</text>',
                   4.5 * TS, TS / 2)
    # The sign text over the gate tiles sits after the lane, so put the lane first
    k <- regexpr('<text', svg, fixed = TRUE)
    if (k > 0) svg <- paste0(substr(svg, 1, k - 1), lane, substr(svg, k, nchar(svg)))
    return(r4_under(svg, txt))
  }
  svg
}

if (R4_ON_MAP && !isTRUE(attr(render_map, "r4_wrapped"))) {
  r4_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- r4_base_render(mk, pos)
    tryCatch(r4_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "r4_wrapped") <- TRUE
}

# The gate arm is drawn last, so it shows up or down for this coach
if (R4_ON_MAP && exists("lw_map_svg", mode = "function") && !isTRUE(attr(lw_map_svg, "r4_wrapped"))) {
  r4_base_lw_svg <- lw_map_svg
  lw_map_svg <- function(svg, mk, pos, rv) {
    svg <- r4_base_lw_svg(svg, mk, pos, rv)
    if (!identical(mk, R4_GATE)) return(svg)
    arm <- tryCatch(r4_gate_svg(r4_has_badges(rv$player)), error = function(e) "")
    sub("</svg>$", paste0(arm, "</svg>"), svg)
  }
  attr(lw_map_svg, "r4_wrapped") <- TRUE
}

# ---- Server ----------------------------------------------------------------
r4_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  if (!R4_ON_MAP) return(invisible())

  # Saying yes to a veteran: mark it, so make_cpu() keeps the creature at Lv 22 or more.
  # Runs before app.R's own Yes, which starts the battle.
  observeEvent(input$choice_yes, {
    if (is.null(session)) return()
    t <- rv$pending_trainer
    if (identical(rv$dlg_action, "trainer") && !is.null(t) && t %in% R4_VETS && identical(rv$map, R4_MAP))
      session$userData$r4_vet <- list(id = t, at = Sys.time())
  }, priority = 20)

  # Walking onto the road at night: who's out
  observeEvent(rv$map, {
    if (!identical(rv$map, R4_MAP) || is.null(rv$player) || !is.null(rv$dlg_action) || !r4_night(rv)) return()
    k <- tryCatch(r4_kinds(rv), error = function(e) character(0))
    if (!length(k)) return()
    extra <- sprintf("It's dark on the ridge. %s %s out in the grass.",
                     paste(k, collapse = ", "), if (length(k) == 1) "is" else "are")
    rv$dialog <- paste(c(if (nzchar(rv$dialog %||% "")) rv$dialog, extra), collapse = " ")
  }, ignoreInit = TRUE)
}
