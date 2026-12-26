# ============================================================
# Court Legends  -  The Warehouse (its own module)
#
# An old warehouse on Route 4, the road to Champions City. It sits on the
# open ground left of the tall grass, halfway down the road. The lights
# in there were never fixed, so the whole place runs in the dark.
#
#   - Inside: a concrete court between stacks of crates, lit by a few
#     hanging lamps. The Warehouse Crew runs it: Pickpocket Pia and
#     Forklift Frank, then Night Shift Nyla once you've beaten both.
#   - Dim lights: steals come easier in here. Every steal try (Steal, or a
#     defense specialty that plays like Steal) gets +8 on its steal chance
#     before the usual drive and jumper rules. The usual top limit on a
#     steal still holds. Same rule for both sides: your steals and the
#     CPU's steals get the same edge.
#   - The crew knows the dark, so the CPU leans a little harder on Steal in
#     here (it sees the same edge you do). It still pays the same stamina.
#   - Concrete floor: it plays like blacktop (drives +3%, threes -2%,
#     court_types.R), rain or shine. It's indoors, so rain never closes it.
#   - Hours: like the other gyms, 8 AM to 10 PM (living_world.R). After
#     10 PM the doors are chained shut.
#   - The crew's creatures are never below Lv 22 (Nyla's never below
#     Lv 24), like the veterans on the road. Same moves, same stamina, same
#     types and evolution rule as yours. No stat cap, no difficulty setting.
#
# How it plugs in: this file patches Route 4's map (four open tiles become
# the building), adds the inside map, and wraps resolve_possession() (the
# steal edge), cpu_def_pick() (the crew's lean), make_cpu() (the crew's
# level floor), ct_pick() from court_types.R (concrete) and render_map()
# (the crates, the dim light and the signs). wh_server() notes when a game
# starts inside. Take this file away and Route 4 is open ground again.
#
# Needs: route4.R (the Warehouse is on Route 4; without it this file does
# nothing), which needs route3.R. living_world.R for the gym hours.
# new_creatures.R gives Pia a Nightswipe and Frank a Box Out; without it
# they bring Swishtail and Dunkadon.
#
# Test on your laptop:
#   options(cl_test_clock = "23:30")    # after 10 PM the Warehouse is shut
#   options(cl_test_weather = "rain")   # outdoor courts close, the Warehouse stays open
#   options(cl_test_clock = NULL, cl_test_weather = NULL)   # back to real time
# ============================================================

# ---- Picks (placeholder names and numbers, change any of them) ------------
WH_MAP        <- "warehouse"
WH_NAME       <- "The Warehouse"
WH_STEAL_EDGE <- 0.08          # added to every steal chance in here, both sides
WH_CPU_LEAN   <- 0.15          # chance the CPU swaps a Contest or Block call for a Steal in here
WH_FLOOR      <- 22            # the crew's creatures are never below this level
WH_BOSS_FLOOR <- 24            # Night Shift Nyla's creature is never below this level
WH_COURT      <- "blacktop"    # the concrete floor plays like this court type (court_types.R)
WH_DIM        <- 0.40          # how dark the inside is drawn (0 = normal, 1 = black)

WH_WALL  <- "<"                # the building on Route 4
WH_DOOR  <- ">"                # its door
WH_CREW  <- c(",", "/")        # Pickpocket Pia, Forklift Frank
WH_BOSS  <- "`"                # Night Shift Nyla
WH_SPOT  <- list(rows = 9:10, cols = 2:5, door_col = 3)   # where it goes on Route 4

WH_FLOOR_COL <- "#8e9196"      # concrete
WH_STEEL     <- "#4b5563"      # corrugated steel walls
WH_CRATE     <- "#9a6b3c"      # crates

# ---- Route 4: the building goes on the open ground ------------------------
WH_ON_MAP <- local({
  r4 <- get0("R4_MAP", ifnotfound = "route4")
  M  <- if (!is.null(MAPS[[r4]])) MAPS[[r4]]$m else NULL
  !is.null(M) && is.null(MAPS[[WH_MAP]]) &&
    all(M[WH_SPOT$rows, WH_SPOT$cols] == ".") &&
    !any(c(WH_WALL, WH_DOOR, WH_CREW, WH_BOSS) %in%
         c(names(TRAINERS), names(NPCS), names(buildings), DOORS, WALKABLE))
})

if (WH_ON_MAP) {
  WH_R4 <- get0("R4_MAP", ifnotfound = "route4")
  wh_m <- MAPS[[WH_R4]]$m
  wh_m[WH_SPOT$rows, WH_SPOT$cols] <- WH_WALL
  wh_m[max(WH_SPOT$rows), WH_SPOT$door_col] <- WH_DOOR
  MAPS[[WH_R4]]$m <- wh_m
  rm(wh_m)

  # The sign goes on the roof (drawn below), so the door stays clear
  buildings[[WH_WALL]] <- list(door = WH_DOOR, roof = "#374151", label = NULL, wall = "#9ca3af")
  DOORS    <- unlist(lapply(buildings, `[[`, "door"))
  WALKABLE <- unique(c(WALKABLE, WH_DOOR))

  MAPS[[WH_R4]]$exits[[WH_DOOR]] <- list(to = WH_MAP, row = 12, col = 10,
    msg = "The Warehouse. Somebody stopped paying the light bill years ago. In the dark, steals come easier, for everybody. Watch the ball.")

  # ---- Inside -------------------------------------------------------
  # Q  crates     w  concrete     ,  Pia     /  Frank     `  Nyla     O  back to Route 4
  WAREHOUSE <- c(
    "ZZZZZZZZZZZZZZZZZZZZ",
    "ZQQ.QQ...`....QQ.QQZ",
    "ZQQ.QQ.........Q.QQZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "Zww,wwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "Zwwwwwwwwwwwwww/wwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZwwwwwwwwwwwwwwwwwwZ",
    "ZQQQ.QQwwwwwwQQ.QQQZ",
    "ZQQQ.QQwwwwwwQQ.QQQZ",
    "ZZZZZZZZZOOZZZZZZZZZ"
  )
  MAPS[[WH_MAP]] <- list(m = to_matrix(WAREHOUSE), name = WH_NAME,
                         ground = WH_FLOOR_COL, path = WH_FLOOR_COL, exit = "#3a3f47", floor = WH_FLOOR_COL,
                         courts = list(list(box = c(4, 10, 2, 19), line = "#f2e6d0", rim = "#f28c28")),
                         signs  = list(O = "Exit"),
                         exits  = list(O = list(to = WH_R4, row = max(WH_SPOT$rows) + 1, col = WH_SPOT$door_col)))

  WH_PIA_KIND   <- if ("Nightswipe" %in% names(species)) "Nightswipe" else "Swishtail"
  WH_FRANK_KIND <- if ("Box Out" %in% names(species)) "Box Out" else "Dunkadon"
  TRAINERS[[WH_CREW[1]]] <- list(name = "Pickpocket Pia", jersey = "#111827", bg = WH_FLOOR_COL, dir = c(0, 1), bonus = 3,
                                 kind = WH_PIA_KIND, style = "speed", target = 15,
                                 intro = "Can't see much in here, can you? That's the point. First to 15. Hold on to the ball.",
                                 win = "Huh. You kept it tight. Frank's on the other side, and he doesn't let go of anything.",
                                 lose = "Told you to hold on to it. In the dark, the ball's anybody's.")
  TRAINERS[[WH_CREW[2]]] <- list(name = "Forklift Frank", jersey = "#f59e0b", bg = WH_FLOOR_COL, dir = c(0, -1), bonus = 3,
                                 kind = WH_FRANK_KIND, target = 15,
                                 intro = "Twenty years moving crates in here. Moving the ball is easier. First to 15!",
                                 win = "Lifted right off me. Nyla's waiting at the back. She runs the night shift.",
                                 lose = "Heavy lifting, coach. Shoot more jumpers, they're harder to pick off.")
  TRAINERS[[WH_BOSS]] <- list(name = "Night Shift Nyla", jersey = "#7c3aed", bg = WH_FLOOR_COL, dir = NULL, bonus = 3,
                              kind = "Zoomander", style = "speed", target = 15,
                              requires = WH_CREW,
                              not_ready = "Night Shift Nyla: The crew plays first. Beat Pia and Frank, then come find me back here.",
                              intro = "Nyla: Nobody fixed the lights because I like it dark. I see every pass coming. First to 15!",
                              win = "Nyla: You played my game in my building and won. Respect. The road to Champions City is all yours.",
                              lose = "Nyla: Lights out. Keep the ball high, and make them gamble.")
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Indoors: the gym hours apply, rain doesn't (living_world.R)
  if (exists("LW_GYM_MAPS")) LW_GYM_MAPS <- unique(c(LW_GYM_MAPS, WH_MAP))
}

# ---- Is this game being played in the Warehouse? (set by wh_server) ---------
wh_live <- function() {
  s <- shiny::getDefaultReactiveDomain()
  !is.null(s) && isTRUE(s$userData$wh_dim)
}

# Is this defense a steal try? (Steal, or a specialty that plays like Steal)
wh_is_steal <- function(def_move) {
  if (identical(def_move, "Steal")) return(TRUE)
  sp <- ds_call("ds_spec", NULL, def_move)
  identical(sp$base, "Steal")
}

# ---- Dim lights: every steal try gets the edge, both sides -----------------
# The steal chance in resolve_possession() is
#   0.20 + (defender speed - ball handler speed) / 300 + ...
# so the edge rides in as a little defender speed for this one possession,
# and comes right back off afterward. Speed isn't used anywhere else on D.
if (WH_ON_MAP && !isTRUE(attr(resolve_possession, "wh_wrapped"))) {
  wh_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    on <- isTRUE(tryCatch(wh_live() && wh_is_steal(def_move) && !is.null(def$speed),
                          error = function(e) FALSE))
    if (!on) return(wh_base_possession(att, def, off_move, def_move))
    bump <- WH_STEAL_EDGE * 300
    def$speed <- def$speed + bump
    res <- wh_base_possession(att, def, off_move, def_move)
    if (!is.null(res$def$speed)) res$def$speed <- res$def$speed - bump
    if (isTRUE(res$stolen) && is.character(res$msg)) res$msg <- paste(res$msg, "The dark helped.")
    res
  }
  attr(resolve_possession, "wh_wrapped") <- TRUE
}

# ---- The crew knows the dark: the CPU leans on Steal in here ------------------
if (WH_ON_MAP && !isTRUE(attr(cpu_def_pick, "wh_wrapped"))) {
  wh_base_def_pick <- cpu_def_pick
  cpu_def_pick <- function(cpu, ctx = NULL) {
    pick <- wh_base_def_pick(cpu, ctx)
    swap <- isTRUE(tryCatch(wh_live() && pick %in% c("Contest", "Block") &&
                              cpu$stamina >= def_moves$Steal$cost && runif(1) < WH_CPU_LEAN,
                            error = function(e) FALSE))
    if (swap) "Steal" else pick
  }
  attr(cpu_def_pick, "wh_wrapped") <- TRUE
}

# ---- The crew's level floor ---------------------------------------------------
wh_fresh <- function(x) !is.null(x) && as.numeric(difftime(Sys.time(), x$at, units = "secs")) < 5
wh_floor_for <- function(id) if (identical(id, WH_BOSS)) WH_BOSS_FLOOR else WH_FLOOR

if (WH_ON_MAP && !isTRUE(attr(make_cpu, "wh_wrapped"))) {
  wh_base_make_cpu <- make_cpu
  make_cpu <- function(level, kind = NULL, ...) {
    s <- shiny::getDefaultReactiveDomain()
    if (!is.null(s)) {
      v <- s$userData$wh_crew
      if (wh_fresh(v) && identical(TRAINERS[[v$id]]$kind, kind)) {
        s$userData$wh_crew <- NULL
        level <- max(wh_floor_for(v$id), level)
      }
    }
    wh_base_make_cpu(level, kind = kind, ...)
  }
  attr(make_cpu, "wh_wrapped") <- TRUE
}

# ---- Concrete floor: plays like blacktop, rain or shine (court_types.R) -------
if (WH_ON_MAP && exists("ct_pick", mode = "function") && !isTRUE(attr(ct_pick, "wh_wrapped"))) {
  wh_base_ct_pick <- ct_pick
  ct_pick <- function(rv) {
    if (isTRUE(identical(rv$map, WH_MAP)) && WH_COURT %in% names(CT_COURTS)) {
      league <- isTRUE(get0("LG_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(lg_active(rv), error = function(e) FALSE))
      if (!league) return(WH_COURT)
    }
    wh_base_ct_pick(rv)
  }
  attr(ct_pick, "wh_wrapped") <- TRUE
}

# ---- Drawing ------------------------------------------------------------------
wh_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

wh_text <- function(x, y, label, size = 11, fill = "#f2e6d0", spacing = 0) {
  sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="%g" font-family="Segoe UI, sans-serif" font-weight="700" fill="%s" letter-spacing="%g">%s</text>',
          x, y, size, fill, spacing, label)
}

# A crate: a wooden box with a cross brace
wh_crate <- function(i, j) {
  x <- (j - 1) * TS; y <- (i - 1) * TS
  sprintf(paste0('<rect x="%g" y="%g" width="%d" height="%d" fill="%s"/>',
                 '<rect x="%g" y="%g" width="%d" height="%d" fill="%s" stroke="#5c3d1e" stroke-width="2"/>',
                 '<path d="M%g %g L%g %g M%g %g L%g %g" stroke="#5c3d1e" stroke-width="1.5"/>'),
          x, y, TS, TS, WH_FLOOR_COL,
          x + 2, y + 2, TS - 4, TS - 4, WH_CRATE,
          x + 3, y + 3, x + TS - 3, y + TS - 3, x + TS - 3, y + 3, x + 3, y + TS - 3)
}

wh_draw <- function(svg, mk) {
  if (identical(mk, get0("WH_R4", ifnotfound = "route4"))) {
    # The name on the roof
    x <- (mean(range(WH_SPOT$cols)) - 0.5) * TS; y <- (min(WH_SPOT$rows) - 0.5) * TS
    return(sub("</svg>$", paste0(wh_text(x, y, "Warehouse"), "</svg>"), svg))
  }
  if (!identical(mk, WH_MAP)) return(svg)
  M <- MAPS[[WH_MAP]]$m
  W <- ncol(M) * TS; H <- nrow(M) * TS
  svg <- gsub('fill="#4a2f1d"', sprintf('fill="%s"', WH_STEEL), svg, fixed = TRUE)   # steel, not gym brick
  bits <- character(0)
  # Crates where the gym would have seats
  idx <- which(M == "Q", arr.ind = TRUE)
  for (k in seq_len(nrow(idx))) bits <- c(bits, wh_crate(idx[k, 1], idx[k, 2]))
  # Name on the back wall
  bits <- c(bits, wh_text(W / 2, TS / 2, "THE WAREHOUSE", 12, spacing = 2))
  # Dim light: a dark wash over the floor, with a pool of light under each lamp.
  # It sits under the court lines and the people, so you can always see them.
  lamps <- list(c(5, 5), c(7, 10.5), c(9, 16))
  bits <- c(bits,
    '<defs><radialGradient id="wh-lamp"><stop offset="0" stop-color="#ffe9a8" stop-opacity="0.45"/><stop offset="1" stop-color="#ffe9a8" stop-opacity="0"/></radialGradient></defs>',
    sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#0b0d14" opacity="%g" pointer-events="none"/>', W, H, WH_DIM))
  for (l in lamps) {
    cx <- (l[2] - 0.5) * TS; cy <- (l[1] - 0.5) * TS
    bits <- c(bits, sprintf(paste0(
      '<g shape-rendering="auto" pointer-events="none"><circle cx="%g" cy="%g" r="%g" fill="url(#wh-lamp)"/>',
      '<line x1="%g" y1="%d" x2="%g" y2="%g" stroke="#1f2937" stroke-width="1.5"/>',
      '<path d="M%g %g h12 l-3 -5 h-6 z" fill="#1f2937"/><circle cx="%g" cy="%g" r="2.5" fill="#ffe9a8"/></g>'),
      cx, cy, 2.6 * TS, cx, TS, cx, cy - 22, cx - 6, cy - 17, cx, cy - 15))
  }
  wh_under(svg, paste(bits, collapse = ""))
}

if (WH_ON_MAP && !isTRUE(attr(render_map, "wh_wrapped"))) {
  wh_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- wh_base_render(mk, pos)
    tryCatch(wh_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "wh_wrapped") <- TRUE
}

# ---- Server: games inside, and the crew's floor --------------------------------
wh_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  if (!WH_ON_MAP) return(invisible())

  # Saying yes to the crew: mark it, so make_cpu() keeps the creature at the floor.
  # Runs before app.R's own Yes, which starts the battle.
  observeEvent(input$choice_yes, {
    if (is.null(session)) return()
    t <- rv$pending_trainer
    if (identical(rv$dlg_action, "trainer") && !is.null(t) && t %in% c(WH_CREW, WH_BOSS) && identical(rv$map, WH_MAP))
      session$userData$wh_crew <- list(id = t, at = Sys.time())
  }, priority = 20)

  # A game starts inside: the lights are dim for both sides
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    league <- isTRUE(get0("LG_ON", ifnotfound = FALSE)) && isTRUE(tryCatch(lg_active(rv), error = function(e) FALSE))
    on <- isTRUE(rv$stage %in% c("battle", "duo")) && identical(rv$map, WH_MAP) && !league
    session$userData$wh_dim <- on
    if (on) rv$log <- c(sprintf("The Warehouse: the lights are dim. Every steal try gets +%.0f%%, for both sides.", WH_STEAL_EDGE * 100),
                        rv$log)
  })
}
