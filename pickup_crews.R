# ============================================================
# Court Legends  -  Wild 2v2 pickup crews (its own module)
#
# Duos hang out on the courts and the paths around the world, waiting for a
# 2v2. Walk up next to one and they ask if you want to run it.
#
#   Where:      one spot on each outdoor map (Rookie Town's court, Route 1,
#               The Cage in Blacktop City, Route 2 and Riverside). About 2 of
#               the 5 spots have a crew at any time.
#   When:       crews move every 3 hours, like the weather. They're out in the
#               daytime (6 AM to 8 PM), and they head home when it rains.
#   The game:   a normal wild 2v2, first to 21, your active creature and your
#               2v2 partner (first on the bench). Their creatures keep
#               real-life hours like every wild creature, and they land around
#               your level, the same as a pickup duo from the Coach Center.
#   Once each:  after you play a crew, they're done for that 3-hour stretch.
#   Need:       a partner on your bench. Without one they tell you to come back.
#
# Crew names and spots are placeholders.
#
# How it plugs in: this file wraps lw_map_svg() from living_world.R to draw the
# crew on the map, and pc_server() (started after start_duo() in app.R) watches
# where you walk. It needs living_world.R for the clock and the rain; without
# it, no crews show up. Take this file away and the crews are gone.
# ============================================================

PC_SPOTS <- list(                     # map = c(row, col), a free tile near a court or on the path
  town      = c(6, 17),               # Rookie Town court
  route1    = c(3, 13),
  city      = c(5, 17),               # The Cage
  route2    = c(13, 17),
  riverside = c(13, 17)
)
PC_HOURS  <- 3      # crews move every 3 hours
PC_ACTIVE <- 2      # crews out at once
PC_CREWS  <- list(  # placeholder names and jersey colors
  list(name = "The Corner Kings",  jersey = c("#e24b4a", "#ffd166")),
  list(name = "The Glass Cleaners", jersey = c("#378add", "#ffffff")),
  list(name = "The Rec Center Rats", jersey = c("#3fb950", "#2c2c2a")),
  list(name = "The Sunday Runners", jersey = c("#f28c28", "#7f77dd")),
  list(name = "The Chain Net Duo",  jersey = c("#d4537e", "#9aa4b2"))
)

pc_lw_ok <- function() isTRUE(get0("LW_ON", ifnotfound = FALSE))

# The 3-hour block right now (by the player's own clock), as a number
pc_block <- function(rv) {
  t <- lw_now(rv)
  as.integer(as.Date(format(t, "%Y-%m-%d"))) * 8L + as.integer(t$hour %/% PC_HOURS)
}

# Which maps have a crew in this block, and which crew it is
pc_lineup <- function(blk) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(blk %% 100000L + 4242L)
  maps <- sample(names(PC_SPOTS), PC_ACTIVE)
  crews <- sample(seq_along(PC_CREWS), PC_ACTIVE)
  setNames(as.list(crews), maps)
}

# The crew on this map right now, or NULL
pc_crew_here <- function(rv, mk = rv$map) {
  if (!pc_lw_ok() || is.null(mk) || !(mk %in% names(PC_SPOTS))) return(NULL)
  if (lw_is_night(rv) || lw_raining(rv)) return(NULL)
  blk <- pc_block(rv)
  up <- pc_lineup(blk)
  i <- up[[mk]]
  if (is.null(i)) return(NULL)
  key <- sprintf("%d-%s", blk, mk)
  if (key %in% (rv$pc_done %||% character(0))) return(NULL)
  c(PC_CREWS[[i]], list(key = key, pos = PC_SPOTS[[mk]]))
}

pc_near <- function(a, b) sum(abs(a - b)) <= 1

# ---- Drawing: two small hoopers and a ball on their tile ----------------------
pc_svg <- function(crew) {
  x <- (crew$pos[2] - 1) * TS; y <- (crew$pos[1] - 1) * TS
  one <- function(dx, col) {
    sprintf(paste0('<rect x="%g" y="%g" width="8" height="10" rx="2" fill="%s" stroke="#14161c" stroke-width="0.8"/>',
                   '<circle cx="%g" cy="%g" r="3.6" fill="#8d5a3b" stroke="#14161c" stroke-width="0.8"/>'),
            x + dx, y + 13, col, x + dx + 4, y + 9)
  }
  paste0('<g pointer-events="none">',
         one(4, crew$jersey[1]), one(16, crew$jersey[2]),
         sprintf('<circle cx="%g" cy="%g" r="3" fill="#f28c28" stroke="#14161c" stroke-width="0.6"/>', x + 14, y + 25),
         '</g>')
}

if (exists("lw_map_svg", mode = "function") && !isTRUE(attr(lw_map_svg, "pc_wrapped"))) {
  pc_base_map_svg <- lw_map_svg
  lw_map_svg <- function(svg, mk, pos, rv) {
    out <- pc_base_map_svg(svg, mk, pos, rv)
    crew <- tryCatch(pc_crew_here(rv, mk), error = function(e) NULL)
    if (is.null(crew)) return(out)
    sub("</svg>$", paste0(pc_svg(crew), "</svg>"), out)
  }
  attr(lw_map_svg, "pc_wrapped") <- TRUE
}

# ---- Walking up to a crew -----------------------------------------------------
# start_duo is app.R's start_duo(trainer, id)
pc_server <- function(input, output, rv, start_duo) {
  observeEvent(rv$pos, {
    if (!identical(rv$stage, "town") || is.null(rv$player) || is.null(rv$pos)) return()
    crew <- tryCatch(pc_crew_here(rv), error = function(e) NULL)
    if (is.null(crew) || !pc_near(rv$pos, crew$pos)) { rv$pc_asked <- NULL; return() }
    if (identical(rv$pc_asked, crew$key)) return()      # they already asked; step away and back to ask again
    if (!is.null(rv$dlg_action) || nzchar(rv$dialog %||% "")) return()
    rv$pc_asked <- crew$key
    if (length(rv$player$bench %||% list()) < 1) {
      rv$dialog <- sprintf("%s: We only run twos. Come back with a partner on your squad.", crew$name)
      return()
    }
    rv$pc_offer <- crew$key
    rv$dialog <- sprintf("%s: You and your partner want a 2v2? First to 21.", crew$name)
    rv$dlg_action <- "pickup"
  }, priority = -10)

  observeEvent(input$choice_yes, {
    key <- rv$pc_offer
    rv$pc_offer <- NULL
    if (is.null(key) || !identical(rv$stage, "town")) return()
    crew <- tryCatch(pc_crew_here(rv), error = function(e) NULL)
    rv$dialog <- ""; rv$dlg_action <- NULL
    if (is.null(crew) || !identical(crew$key, key)) return()   # they left while you were deciding
    rv$pc_done <- c(rv$pc_done %||% character(0), key)
    start_duo(crew$name)
  }, priority = -10)

  observeEvent(input$choice_no, { rv$pc_offer <- NULL }, priority = -10)
}
