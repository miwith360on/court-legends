# ============================================================
# Court Legends  -  Legendary creature quest (its own module)
#
# One rare legend, Eclipsaur, plays at a hidden court in the far corner of
# Riverside. It only shows up at midnight, and only for a coach who has beaten
# every gym leader (Splash and Blur).
#
#   When:    12:00 AM to 12:59 AM by your own clock (living_world.R). A court
#            glows in Riverside's bottom-left corner while it's there.
#   The game: 1v1, first to 15, against Eclipsaur at your level + 3. It plays
#            like a Clutch closer. No type: legends sit outside the type wheel.
#   One shot: one game a night. Win and it joins your squad on the spot (you
#            need a free squad spot before it will play you). Lose and it fades
#            away until the next midnight. Once it's yours, the court stays dark.
#
# Eclipsaur:  SHT 92 | SPD 92 | DEF 92 | STA 140
#             Signature: Moonshot, a 3-pointer that drains 25 of their stamina.
# It's never in the tall grass, the draft or a pickup crew: this is the only
# place to find it. Its level and stats follow the same make_cpu() rules as
# every opponent. Name, stats and the corner are placeholders.
#
# How it plugs in: this file adds the species, wraps make_cpu() (so a random
# opponent is never the legend), lw_awake_kinds() and lw_map_svg() from
# living_world.R, and lq_server() (started after start_battle() in app.R)
# handles the court and the game. It needs living_world.R for the clock. Keep
# this file once Eclipsaur is on your squad: a save whose active creature is a
# species the game doesn't know won't load from a save code.
# ============================================================

LQ_KIND   <- "Eclipsaur"
LQ_MAP    <- "riverside"
LQ_SPOT   <- c(13, 2)
LQ_HOUR   <- 0          # midnight: 12:00 to 12:59 AM
LQ_TARGET <- 15
LQ_BONUS  <- 3
LQ_GYMS   <- c("X", "K")   # Gym Leaders Splash and Blur

species[[LQ_KIND]] <- list(shooting = 92, speed = 92, defense = 92, stamina = 140)
sig_moves[[LQ_KIND]] <- list(name = "Moonshot", stat = "shooting", base = 0.40, pts = 3, cost = 25,
                             effect = "drain", desc = "A 3-pointer from the dark that drains 25 of their stamina")
CL_SECRET_KINDS <- unique(c(get0("CL_SECRET_KINDS", ifnotfound = character(0)), LQ_KIND))
if (exists("LW_NIGHT_KINDS")) LW_NIGHT_KINDS <- unique(c(LW_NIGHT_KINDS, LQ_KIND))

# ---- Keep the legend out of random encounters ----------------------------------------
if (!isTRUE(attr(make_cpu, "lq_wrapped"))) {
  lq_base_make_cpu <- make_cpu
  make_cpu <- function(level, kind = NULL, ...) {
    if (is.null(kind)) kind <- sample(setdiff(names(species), CL_SECRET_KINDS), 1)
    lq_base_make_cpu(level, kind = kind, ...)
  }
  attr(make_cpu, "lq_wrapped") <- TRUE
}
if (exists("lw_awake_kinds", mode = "function") && !isTRUE(attr(lw_awake_kinds, "lq_wrapped"))) {
  lq_base_awake <- lw_awake_kinds
  lw_awake_kinds <- function(rv) {
    k <- setdiff(lq_base_awake(rv), CL_SECRET_KINDS)
    if (length(k)) k else setdiff(names(species), CL_SECRET_KINDS)
  }
  attr(lw_awake_kinds, "lq_wrapped") <- TRUE
}

# ---- Is it there? -------------------------------------------------------------------------
lq_unlocked <- function(p) !is.null(p) && all(LQ_GYMS %in% (p$beaten %||% character(0)))
lq_tonight  <- function(rv) format(lw_now(rv), "%Y-%m-%d")
lq_here <- function(rv, mk = rv$map) {
  p <- rv$player
  if (!isTRUE(get0("LW_ON", ifnotfound = FALSE)) || !identical(mk, LQ_MAP) || !lq_unlocked(p)) return(FALSE)
  if (isTRUE(p$lq$caught) || identical(p$lq$tried, lq_tonight(rv))) return(FALSE)
  floor(lw_hour(rv)) == LQ_HOUR
}

# ---- Drawing: a glowing court in the corner -------------------------------------------------
lq_svg <- function() {
  x <- (LQ_SPOT[2] - 1) * TS; y <- (LQ_SPOT[1] - 1) * TS
  sprintf(paste0('<g pointer-events="none">',
                 '<circle cx="%g" cy="%g" r="%g" fill="#9d97ea" opacity="0.35"><animate attributeName="opacity" values="0.2;0.5;0.2" dur="3s" repeatCount="indefinite"/></circle>',
                 '<rect x="%g" y="%g" width="%g" height="%g" fill="#1d1a3a" stroke="#c9c4ff" stroke-width="1.5"/>',
                 '<circle cx="%g" cy="%g" r="4" fill="none" stroke="#c9c4ff" stroke-width="1.2"/>',
                 '<circle cx="%g" cy="%g" r="2.2" fill="#ffd166"/></g>'),
          x + TS / 2, y + TS / 2, TS * 0.9,
          x + 3, y + 3, TS - 6, TS - 6,
          x + TS / 2, y + TS / 2,
          x + TS / 2, y + 7)
}

if (exists("lw_map_svg", mode = "function") && !isTRUE(attr(lw_map_svg, "lq_wrapped"))) {
  lq_base_map_svg <- lw_map_svg
  lw_map_svg <- function(svg, mk, pos, rv) {
    out <- lq_base_map_svg(svg, mk, pos, rv)
    if (!isTRUE(tryCatch(lq_here(rv, mk), error = function(e) FALSE))) return(out)
    sub("</svg>$", paste0(lq_svg(), "</svg>"), out)
  }
  attr(lw_map_svg, "lq_wrapped") <- TRUE
}

lq_cpu <- function(p) {
  cpu <- make_cpu((p$level %||% 1) + LQ_BONUS, kind = LQ_KIND)
  cpu$persona <- "Clutch"
  cpu <- ds_call("ds_cpu_setup", cpu, cpu, NULL)
  lo_call("lo_cpu", cpu, cpu)
}

# start_battle is app.R's start_battle(trainer, id, rival)
lq_server <- function(input, output, rv, start_battle) {
  observeEvent(rv$pos, {
    if (!identical(rv$stage, "town") || is.null(rv$pos)) return()
    if (!isTRUE(tryCatch(lq_here(rv), error = function(e) FALSE)) || sum(abs(rv$pos - LQ_SPOT)) > 1) { rv$lq_asked <- FALSE; return() }
    if (isTRUE(rv$lq_asked) || !is.null(rv$dlg_action) || nzchar(rv$dialog %||% "")) return()
    rv$lq_asked <- TRUE
    if (length(rv$player$bench %||% list()) + 1 >= SQUAD_MAX) {
      rv$dialog <- sprintf("A court glows in the dark. %s watches you from the far rim, but your squad is full. Make room at a Coach Center first.", LQ_KIND)
      return()
    }
    rv$lq_offer <- TRUE
    rv$dialog <- sprintf("A court glows in the dark. %s, the legend, is waiting. One game, first to %d. Win, and it joins you. Lose, and it's gone until tomorrow night.",
                         LQ_KIND, LQ_TARGET)
    rv$dlg_action <- "legend"
  }, priority = -10)

  observeEvent(input$choice_yes, {
    if (!isTRUE(rv$lq_offer)) return()
    rv$lq_offer <- NULL
    rv$dialog <- ""; rv$dlg_action <- NULL
    if (!identical(rv$stage, "town") || !isTRUE(lq_here(rv))) return()
    p <- rv$player
    p$lq <- p$lq %||% list()
    p$lq$tried <- lq_tonight(rv)          # one shot tonight, win or lose
    rv$player <- p
    start_battle(NULL)                    # a wild game (so no rival), then the legend steps in
    cpu <- lq_cpu(rv$player)
    rv$cpu <- cpu
    rv$target <- LQ_TARGET
    rv$lq_game <- TRUE
    rv$log <- c(persona_line(cpu),
                sprintf("The lights flicker on. %s, THE LEGEND (Lv %d), steps onto the court. First to %d!",
                        toupper(LQ_KIND), cpu$level, LQ_TARGET))
  }, priority = -10)

  observeEvent(input$choice_no, { rv$lq_offer <- NULL }, priority = -10)

  observeEvent(rv$winner, {
    if (!isTRUE(rv$lq_game) || is.null(rv$winner)) return()
    rv$lq_game <- NULL
    p <- rv$player
    p$lq <- p$lq %||% list()
    if (identical(rv$winner, "player") && length(p$bench %||% list()) + 1 < SQUAD_MAX) {
      p$bench <- c(p$bench %||% list(), list(to_recruit(rv$cpu)))
      p$lq$caught <- TRUE
      rv$recruit <- "yes"                 # the recruit box says it joined
      rv$summary <- c(sprintf("LEGEND! %s bows to you and joins your squad.", LQ_KIND), rv$summary)
    } else {
      rv$recruit <- "no"
      rv$summary <- c(sprintf("%s fades into the night. Come back tomorrow at midnight.", LQ_KIND), rv$summary)
    }
    rv$player <- p
    save_game(p)
  })
}
