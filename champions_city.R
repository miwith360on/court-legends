# ============================================================
# Court Legends  -  Champions City (its own module)
#
# The end of the road. Walk out of Route 4's bottom exit and you're in
# Champions City.
#
#   - Summit Arena: a college arena, and the last gym. More seats than any
#     gym in the game, and the loudest crowd. Two gym trainers (Walk-on Wes
#     and Point Guard Paige), then Gym Leader Roar, first to 15. Beat Roar
#     for badge 3, the Lockdown Badge (+2 defense).
#   - The crowd: in the arena the noise follows the score. Once somebody is
#     halfway to the target and it's close (3 points or less), the crowd is
#     LOUD and every shot is 2% harder. When it's close and somebody is 4
#     points or less from winning, the arena is ROARING and every shot is 4%
#     harder. Yours and the CPU's, every shot, the same. The CPU's shot
#     picking sees the same numbers.
#   - Champions Hall: the Champions Gauntlet. Four games back to back, first
#     to 15 each, against the best trainers in the game: Splash, Blur, Roar,
#     then Champion Echo. No breaks in between: no Coach Center, no shop,
#     the next one walks out as soon as you tap the button. Lose once and it
#     starts over from game 1. It needs all three badges.
#   - Champion Echo is the AI rival from ai_rival.R: the brain that learned
#     the game by playing itself. If ai_rival.R and ai_rival_brain.rds are
#     there, Echo picks every move with that brain (same moves, same
#     stamina, same rules as you, no stat boost). Without them Echo plays
#     like any other CPU.
#   - Win the gauntlet and you're the Champion: +500 coins, a Champion line
#     on your creature's Hall of Fame trophies, and the credits roll. You can
#     run the gauntlet again any time to defend the title.
#   - Its own Coach Center and Gear shop, like every other town.
#
# Same rules for everyone: no stat cap, no difficulty setting. The gauntlet
# creatures are higher level (never below Lv 24, Echo never below Lv 26) and
# evolve by the same rule as yours. The arena and the hall keep gym hours
# (8 AM to 10 PM, living_world.R) and stay dry in the rain. The city itself
# is outdoors, so it gets night and rain like the other towns.
#
# How it plugs in: this file adds the champions, arena and chall maps and
# opens Route 4's bottom exit. It wraps make_cpu() (the gauntlet's levels
# and Echo's brain), make_chance() and resolve_possession() (the crowd),
# cpu_def_pick() (so Echo's brain can see who has the ball on defense),
# render_map() (arena seats and the hall's banners), and hf_trophies() from
# hall_of_fame.R. ch_server() runs the gauntlet (it needs start_battle, so
# its hook line sits after start_battle in app.R). Take this file away and
# Route 4's bottom exit is closed again.
#
# Needs: route4.R (Champions City is at the end of Route 4; without it this
# file does nothing). living_world.R for gym hours and night. ai_rival.R
# (loaded before this file) for Echo's brain.
#
# Test on your laptop:
#   options(cl_test_clock = "23:30")    # the arena and the hall are closed
#   options(cl_test_clock = NULL)       # back to real time
# ============================================================

CH_MAP   <- "champions"
CH_ARENA <- "arena"
CH_HALL  <- "chall"
CH_NAME  <- "Champions City"

CH_BADGE      <- "Lockdown Badge"                  # badge 3, from Gym Leader Roar
CH_ALL_BADGES <- c("Shooting Badge", "Speed Badge", CH_BADGE)
CH_CROWD <- list(loud = -0.02, roar = -0.04)       # every shot, both sides
CH_CROWD_CLOSE <- 3                                # points apart (or less) for LOUD, once someone is halfway
CH_CROWD_END   <- 4                                # points from winning for ROARING

CH_LEADER <- "~"                                   # Gym Leader Roar
CH_GYM_TRAINERS <- c("(", ")")                     # Walk-on Wes, Point Guard Paige
CH_GAUNTLET <- c("|", "ch_blur", "ch_roar", "ch_echo")   # game 1 to 4 ("|" stands in the hall)
CH_FLOOR  <- c(24, 24, 24, 26)                     # lowest level for each gauntlet game
CH_PRIZE  <- 500                                   # coins for winning the gauntlet

# ---- The maps ------------------------------------------------------------
# [ ]  Summit Arena and its door    { }  Champions Hall and its door
# -  Superfan Faye    C/p Coach Center    S/s Gear shop    U back to Route 4
CHAMPIONS <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "T.CCCCC..##..SSSSS.T",
  "T.CCCCC..##..SSSSS.T",
  "T.CCpCC..##..SSsSS.T",
  "T##################T",
  "T........##........T",
  "T.[[[[[[.##.{{{{{{.T",
  "T.[[[[[[.##.{{{{{{.T",
  "T.[[[[[[.##.{{{{{{.T",
  "T.[[[][[.##.{{}{{{.T",
  "T##################T",
  "T........##.....-..T",
  "T..TT....##....TT..T",
  "TTTTTTTTTTTTTTTTTTTT"
)
# The arena: seats on every side. ( and ) the gym trainers, ~ Roar.
ARENA <- c(
  "ZZZZZZZZZZZZZZZZZZZZ",
  "ZQQQQQQQ.~..QQQQQQQZ",
  "ZQQQQQQQ....QQQQQQQZ",
  "ZQwwwwwwwwwwwwwwwwQZ",
  "ZQww(wwwwwwwwwwwwwQZ",
  "ZQwwwwwwwwwwwwwwwwQZ",
  "ZQwwwwwwwwwwwwwwwwQZ",
  "ZQwwwwwwwwwwww)wwwQZ",
  "ZQwwwwwwwwwwwwwwwwQZ",
  "ZQwwwwwwwwwwwwwwwwQZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZQQQQQQwwwwwwQQQQQQZ",
  "ZZZZZZZZZOOZZZZZZZZZ"
)
# The hall: one court, Splash waiting at the far end to start the gauntlet.
CHALL <- c(
  "ZZZZZZZZZZZZZZZZZZZZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zwwwwwwww|wwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZZZZZZZZZOOZZZZZZZZZ"
)

CH_ON_MAP <- local({
  !is.null(MAPS$route4) && is.null(MAPS[[CH_MAP]]) && is.null(MAPS[[CH_ARENA]]) && is.null(MAPS[[CH_HALL]]) &&
    all(nchar(CHAMPIONS) == 20) && all(nchar(ARENA) == 20) && all(nchar(CHALL) == 20) &&
    !any(c("[", "]", "{", "}", "-", CH_LEADER, CH_GYM_TRAINERS, CH_GAUNTLET) %in%
         c(names(TRAINERS), names(NPCS), names(buildings), DOORS, WALKABLE))
})

if (CH_ON_MAP) {
  buildings[["["]] <- list(door = "]", roof = "#7a1f2b", label = "Summit Arena", wall = "#efe3d3")
  buildings[["{"]] <- list(door = "}", roof = "#c9a227", label = "Champions Hall", wall = "#f3ead2")
  DOORS    <- unlist(lapply(buildings, `[[`, "door"))
  WALKABLE <- unique(c(WALKABLE, "]", "}"))

  MAPS[[CH_MAP]] <- list(m = to_matrix(CHAMPIONS), name = CH_NAME,
                         ground = "#b9c2a8", path = "#8d8a84", exit = "#c9b27a",
                         courts = list(),
                         signs  = list(U = "Route 4"),
                         exits  = list(U = list(to = R4_MAP %||% "route4", row = 15),
                                       "]" = list(to = CH_ARENA, row = 12, col = 10,
                                                  msg = "Summit Arena. The biggest crowd in the game, and it gets louder when it's close. Beat Walk-on Wes and Point Guard Paige, then Roar is waiting."),
                                       "}" = list(to = CH_HALL, row = 9, col = 10,
                                                  msg = "Champions Hall. The Champions Gauntlet: four games back to back. Splash is waiting at the far end.")))
  MAPS[[CH_ARENA]] <- list(m = to_matrix(ARENA), name = "Summit Arena",
                           ground = "#7a1f2b", path = "#c98b4f", exit = "#4a1018", floor = "#d9a066",
                           courts = list(list(box = c(4, 10, 3, 18), line = "#ffffff", rim = "#f28c28")),
                           signs  = list(O = "Exit"),
                           exits  = list(O = list(to = CH_MAP, row = 11, col = 6)))
  MAPS[[CH_HALL]] <- list(m = to_matrix(CHALL), name = "Champions Hall",
                          ground = "#2c2c2a", path = "#c9a227", exit = "#6b4a2b", floor = "#c98b4f",
                          courts = list(list(box = c(2, 9, 2, 19), line = "#ffd166", rim = "#ffd166")),
                          signs  = list(O = "Exit"),
                          exits  = list(O = list(to = CH_MAP, row = 11, col = 15)))

  # Route 4's bottom exit: open now
  MAPS[[R4_MAP %||% "route4"]]$exits$B <- list(to = CH_MAP, row = 2,
    msg = "Welcome to Champions City! Summit Arena has the last badge. Champions Hall has the gauntlet. Heal up at the Coach Center first.")

  # The arena's gym trainers and Gym Leader Roar
  CH_WES_KIND   <- if ("Box Out" %in% names(species)) "Box Out" else "Dunkadon"
  CH_PAIGE_KIND <- if ("Swatodile" %in% names(species)) "Swatodile" else "Glasshog"
  TRAINERS[["("]] <- list(name = "Walk-on Wes", jersey = "#7a1f2b", bg = "#d9a066", dir = c(0, 1), bonus = 2,
                          kind = CH_WES_KIND,
                          intro = "Summit Arena trainer! I walked on and never left. Listen to that crowd. Let's run it!",
                          win = "You didn't even hear the crowd, did you? Paige is next.",
                          lose = "The noise got you. Take good shots when it gets loud.")
  TRAINERS[[")"]] <- list(name = "Point Guard Paige", jersey = "#7a1f2b", bg = "#d9a066", dir = c(0, -1), bonus = 2,
                          kind = CH_PAIGE_KIND, style = "speed",
                          intro = "Summit Arena trainer! I run the point and I run the crowd. Keep up!",
                          win = "Okay, you can play in here. Roar's at the far end. Good luck.",
                          lose = "Crowd's on my side tonight. Come back when you're ready for the noise.")
  TRAINERS[[CH_LEADER]] <- list(name = "Gym Leader Roar", jersey = "#2c2c2a", bg = "#7a1f2b", dir = NULL, bonus = 3,
                                kind = "Glasshog", boost = 8, boost_stat = "defense", leader = TRUE,
                                requires = CH_GYM_TRAINERS, badge = CH_BADGE, badge_stat = "defense", target = 15,
                                not_ready = "Roar: Hear that? They're not here for you yet. Beat both of my gym trainers first.",
                                after = "Roar: The Lockdown Badge looks right on you. Champions Hall is across the street. The gauntlet's waiting.",
                                intro = "Roar: Welcome to Summit Arena. Nobody scores in here when it gets loud, and it always gets loud. First to 15!",
                                win = "Roar: ...You played through the noise. Take the Lockdown Badge. Now go see Splash at Champions Hall.",
                                lose = "Roar: That's my crowd, coach. Lock in on defense and make them earn it.")

  # The Champions Gauntlet: the best trainers in the game, back to back
  TRAINERS[["|"]] <- list(name = "Splash", jersey = "#2c2c2a", bg = "#c98b4f", dir = NULL, bonus = 3,
                          kind = "Blazehoop", style = "shooter", boost = 16, target = 15,
                          requires = CH_LEADER,
                          not_ready = "Splash: The gauntlet's for coaches with all three badges. Go take Roar's Lockdown Badge at Summit Arena first.",
                          intro = "Welcome to the Champions Gauntlet. Four games, back to back, first to 15 each. Me, Blur, Roar, then the Champion. No breaks. Lose once and you start over. Ready?",
                          win = "You've still got the touch. Blur's already on the floor.",
                          lose = "The gauntlet starts over, coach. Rest up and run it back.")
  TRAINERS[["ch_blur"]] <- list(name = "Blur", jersey = "#2c2c2a", bg = "#c98b4f", dir = NULL, bonus = 3,
                                kind = "Swishtail", style = "speed", boost = 8, boost_stat = "speed", target = 15,
                                intro = "No break for you. Keep up!",
                                win = "Still can't stay in front of you. Roar's up.",
                                lose = "Too fast! The gauntlet starts over from Splash.")
  TRAINERS[["ch_roar"]] <- list(name = "Roar", jersey = "#2c2c2a", bg = "#c98b4f", dir = NULL, bonus = 3,
                                kind = "Glasshog", boost = 8, boost_stat = "defense", target = 15,
                                intro = "No crowd in here. Just you, me and the lockdown.",
                                win = "Go on. The Champion's waiting.",
                                lose = "Locked up. The gauntlet starts over from Splash.")
  TRAINERS[["ch_echo"]] <- list(name = "Champion Echo", jersey = "#ffd166", bg = "#c98b4f", dir = NULL, bonus = 4,
                                kind = "Rimrattler", target = 15,
                                intro = "I learned this game by playing myself, thousands of times. I've seen every move you have. First to 15.",
                                win = "...I never saw that coming. You're the Champion now.",
                                lose = "I've played this game more than anyone. The gauntlet starts over from Splash.")

  NPCS[["-"]] <- list(name = "Superfan Faye", jersey = "#7a1f2b", bg = MAPS[[CH_MAP]]$ground,
                      text = "Superfan Faye: I haven't missed a game at Summit Arena in ten years! When it's close we get LOUD, and every shot gets harder, for both teams. Take your best shots when it's quiet.")
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Gym leaders' specialties (defense_specialists.R): the same ones in the gauntlet
  if (exists("DS_CPU")) {
    DS_CPU[[CH_LEADER]] <- "blocks"
    DS_CPU[["|"]] <- DS_CPU$X %||% "cold"
    DS_CPU[["ch_blur"]] <- DS_CPU$K %||% "steals"
    DS_CPU[["ch_roar"]] <- "blocks"
  }

  # Cass and Blur point the way
  if (!is.null(TRAINERS[["?"]]))
    TRAINERS[["?"]]$win <- "That's a captain's game. Champions City is right down the road. Go get that third badge."
  if (!is.null(TRAINERS$K))
    TRAINERS$K$after <- "Blur: Still can't believe you kept up with me. The road south goes all the way to Champions City."

  # The city is outdoors. The arena and the hall keep gym hours and stay dry.
  if (exists("LW_OUTDOORS"))    LW_OUTDOORS    <- unique(c(LW_OUTDOORS, CH_MAP))
  if (exists("LW_GYM_MAPS"))    LW_GYM_MAPS    <- unique(c(LW_GYM_MAPS, CH_ARENA, CH_HALL))
  if (exists("CT_INDOOR_MAPS")) CT_INDOOR_MAPS <- unique(c(CT_INDOOR_MAPS, CH_ARENA, CH_HALL))

  # The Champion title belongs to the coach. Each creature keeps its own count.
  COACH_FIELDS <- unique(c(COACH_FIELDS, "ch_champion"))

  # The credits know about the new gym leader and the Champion
  if (exists("CREDITS")) {
    for (i in seq_along(CREDITS)) {
      if (identical(CREDITS[[i]]$head, "Gym leaders") && !any(grepl("Roar", CREDITS[[i]]$lines)))
        CREDITS[[i]]$lines <- c(CREDITS[[i]]$lines, "Roar  -  Summit Arena")
      if (identical(CREDITS[[i]]$head, "Also featuring") && !any(grepl("Echo", CREDITS[[i]]$lines)))
        CREDITS[[i]]$lines <- c(sub("Rookie Town to Riverside", "Rookie Town to Champions City", CREDITS[[i]]$lines, fixed = TRUE),
                                "Champion Echo, who learned the game by playing itself")
    }
  }
}

# ---- The crowd -------------------------------------------------------------
ch_session <- function() shiny::getDefaultReactiveDomain()

# How loud it is right now: NULL, "loud" or "roar"
ch_crowd_level <- function(a_pts, b_pts, target) {
  a_pts <- a_pts %||% 0; b_pts <- b_pts %||% 0; target <- target %||% 11
  if (abs(a_pts - b_pts) > CH_CROWD_CLOSE || max(a_pts, b_pts) < target / 2) return(NULL)   # it builds as the game goes
  if (max(a_pts, b_pts) >= target - CH_CROWD_END) "roar" else "loud"
}
ch_crowd_now <- function(att, def) {
  s <- ch_session()
  cr <- if (is.null(s)) NULL else s$userData$ch_crowd
  if (is.null(cr)) return(NULL)
  ch_crowd_level(att$points, def$points, cr$target)
}

if (CH_ON_MAP && !isTRUE(attr(make_chance, "ch_wrapped"))) {
  ch_base_chance <- make_chance
  make_chance <- function(attacker, defender, move) {
    ch <- ch_base_chance(attacker, defender, move)
    lv <- tryCatch(ch_crowd_now(attacker, defender), error = function(e) NULL)
    if (!is.null(lv)) ch <- ch + CH_CROWD[[lv]]
    ch
  }
  attr(make_chance, "ch_wrapped") <- TRUE
}

# The play-by-play says when the noise goes up
if (CH_ON_MAP && !isTRUE(attr(resolve_possession, "ch_wrapped"))) {
  ch_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    lv <- tryCatch(ch_crowd_now(att, def), error = function(e) NULL)
    r <- ch_base_possession(att, def, off_move, def_move)
    tryCatch({
      s <- ch_session()
      if (!is.null(s) && !is.null(s$userData$ch_crowd)) {
        was <- s$userData$ch_crowd$last %||% "quiet"
        now <- lv %||% "quiet"
        if (!identical(was, now)) {
          note <- switch(now,
            loud  = "(The crowd is LOUD: every shot is 2% harder.)",
            roar  = "(Summit Arena is ROARING: every shot is 4% harder!)",
            quiet = "(The crowd settles down.)")
          r$msg <- paste(r$msg, note)
          s$userData$ch_crowd$last <- now
        }
      }
    }, error = function(e) NULL)
    r
  }
  attr(resolve_possession, "ch_wrapped") <- TRUE
}

# ---- The gauntlet's levels and Echo's brain --------------------------------
ch_fresh <- function(x) !is.null(x) && as.numeric(difftime(Sys.time(), x$at, units = "secs")) < 5

if (CH_ON_MAP && !isTRUE(attr(make_cpu, "ch_wrapped"))) {
  ch_base_make_cpu <- make_cpu
  make_cpu <- function(level, kind = NULL, ...) {
    s <- ch_session()
    g <- if (is.null(s)) NULL else s$userData$ch_next
    brain <- FALSE
    if (ch_fresh(g) && identical(TRAINERS[[g$id]]$kind, kind)) {
      s$userData$ch_next <- NULL
      k <- match(g$id, CH_GAUNTLET)
      level <- max(CH_FLOOR[k], level)
      brain <- identical(g$id, "ch_echo")
    }
    cpu <- ch_base_make_cpu(level, kind = kind, ...)
    if (brain) cpu$brain <- TRUE   # ai_rival.R picks Echo's moves (ignored without it)
    cpu
  }
  attr(make_cpu, "ch_wrapped") <- TRUE
}

# On defense the brain needs to see who has the ball. The battle doesn't pass
# the player to cpu_def_pick(), so this fills it in for a brain creature only.
if (CH_ON_MAP && exists("cpu_def_pick", mode = "function") && !isTRUE(attr(cpu_def_pick, "ch_wrapped"))) {
  ch_base_def_pick <- cpu_def_pick
  cpu_def_pick <- function(cpu, ctx = NULL) {
    if (isTRUE(cpu$brain) && is.null(ctx$player)) {
      s <- ch_session()
      rv <- if (is.null(s)) NULL else s$userData$ch_rv
      if (!is.null(rv)) {
        ctx <- ctx %||% list()
        ctx$player <- tryCatch(shiny::isolate(rv$player), error = function(e) NULL)
      }
    }
    ch_base_def_pick(cpu, ctx)
  }
  attr(cpu_def_pick, "ch_wrapped") <- TRUE
}

ch_brain_on <- function() isTRUE(get0("AR_ON", ifnotfound = FALSE)) && !is.null(get0("AR_BRAIN", ifnotfound = NULL))

# ---- Hall of Fame: the Champion trophy --------------------------------------
if (CH_ON_MAP && exists("hf_trophies", mode = "function") && !isTRUE(attr(hf_trophies, "ch_wrapped"))) {
  ch_base_hf_trophies <- hf_trophies
  hf_trophies <- function(cr) {
    t <- ch_base_hf_trophies(cr)
    n <- cr$ch_titles %||% 0
    if (n > 0) t <- c(t, if (n == 1) "Champions City Champion" else sprintf("Champions City Champion x%d", n))
    t
  }
  attr(hf_trophies, "ch_wrapped") <- TRUE
}

# ---- Drawing ---------------------------------------------------------------
ch_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

ch_title <- function(txt, M, col = "#f2e6d0") {
  sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="13" font-family="Segoe UI, sans-serif" font-weight="800" fill="%s" letter-spacing="2">%s</text>',
          ncol(M) * TS / 2, TS / 2, col, txt)
}

# Fans in the seats: little heads in the team colors
ch_fans <- function(M) {
  idx <- which(M == "Q", arr.ind = TRUE)
  cols <- c("#7a1f2b", "#f2e6d0", "#ffd166", "#5b3a29")
  paste(vapply(seq_len(nrow(idx)), function(k) {
    i <- idx[k, 1]; j <- idx[k, 2]
    sprintf('<circle cx="%g" cy="%g" r="4" fill="%s"/><circle cx="%g" cy="%g" r="4" fill="%s"/>',
            (j - 1) * TS + 8, (i - 1) * TS + 9, cols[(i + j) %% 4 + 1],
            (j - 1) * TS + 20, (i - 1) * TS + 9, cols[(i + 2 * j) %% 4 + 1])
  }, character(1)), collapse = "")
}

# The hall's banners: one for each game of the gauntlet
ch_banners <- function() {
  names <- vapply(CH_GAUNTLET, function(id) toupper(sub("^Champion ", "", TRAINERS[[id]]$name)), character(1))
  xs <- c(3, 7.5, 12.5, 17) * TS
  paste(vapply(seq_along(xs), function(k)
    sprintf('<g shape-rendering="auto" pointer-events="none"><path d="M%g %g h44 v20 l-22 8 l-22 -8 z" fill="%s"/><text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="8" font-family="Segoe UI, sans-serif" font-weight="800" fill="#14161c">%s</text></g>',
            xs[k] - 22, 2, if (k == 4) "#ffd166" else "#c9a227", xs[k], 13, names[k]), character(1)), collapse = "")
}

ch_draw <- function(svg, mk) {
  if (mk %in% c(CH_ARENA, CH_HALL))   # light Exit sign on the dark floor
    svg <- gsub('fill="#3a2a1a">Exit</text>', 'fill="#f2e6d0">Exit</text>', svg, fixed = TRUE)
  if (identical(mk, CH_ARENA)) {
    svg <- gsub('fill="#4a2f1d"', 'fill="#4a1018"', svg, fixed = TRUE)   # maroon walls
    M <- MAPS[[CH_ARENA]]$m
    return(ch_under(svg, paste0(ch_fans(M), ch_title("SUMMIT ARENA", M))))
  }
  if (identical(mk, CH_HALL)) {
    svg <- gsub('fill="#4a2f1d"', 'fill="#2c2c2a"', svg, fixed = TRUE)   # dark walls
    M <- MAPS[[CH_HALL]]$m
    return(paste0(sub("</svg>$", "", svg), ch_banners(), "</svg>"))
  }
  svg
}

if (CH_ON_MAP && !isTRUE(attr(render_map, "ch_wrapped"))) {
  ch_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- ch_base_render(mk, pos)
    tryCatch(ch_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "ch_wrapped") <- TRUE
}

# ---- The credits, for a new Champion ----------------------------------------
ch_credits_css <- "
.ch-champ { text-align: center; font-family: 'Segoe UI', sans-serif; margin-bottom: 10px; }
.ch-champ .ch-big { font-size: 30px; font-weight: 800; letter-spacing: 4px; color: #ffd166; }
.ch-champ .ch-who { font-size: 15px; color: #e8e8e8; }
.ch-credits .cl-roll.cl-still { overflow: hidden; -webkit-mask-image: linear-gradient(transparent, #000 12%, #000 88%, transparent);
                                mask-image: linear-gradient(transparent, #000 12%, #000 88%, transparent); }
.ch-credits .cl-roll.cl-still .cl-roll-inner { position: absolute; padding: 0; animation: cl-roll-up 38s linear infinite; }
@media (prefers-reduced-motion: reduce) {
  .ch-credits .cl-roll.cl-still { overflow-y: auto; -webkit-mask-image: none; mask-image: none; }
  .ch-credits .cl-roll.cl-still .cl-roll-inner { position: static; animation: none; }
}
"

ch_show_credits <- function(p) {
  who <- sprintf("%s, Lv %d  |  %s", p$name %||% "Your creature", p$level %||% 1, format(Sys.Date(), "%b %d, %Y"))
  times <- p$ch_champion %||% 1
  showModal(modalDialog(
    tags$style(HTML(ch_credits_css)),
    div(class = "ch-champ",
        div(class = "ch-big", "CHAMPION"),
        div(class = "ch-who", who),
        if (times > 1) div(class = "ch-who", sprintf("Title defense #%d", times - 1))),
    div(class = "ch-credits", credits_ui()),
    title = NULL, easyClose = TRUE, footer = modalButton("Back to the game")))
}

# ---- Server ----------------------------------------------------------------
ch_server <- function(input, output, rv, start_battle, session = shiny::getDefaultReactiveDomain()) {
  if (!CH_ON_MAP) return(invisible())
  if (!is.null(session)) session$userData$ch_rv <- rv

  ch_mark <- function(id) if (!is.null(session)) session$userData$ch_next <- list(id = id, at = Sys.time())
  ch_header <- function(k) {
    tr <- TRAINERS[[CH_GAUNTLET[k]]]
    c(if (k > 1) sprintf("%s: %s", tr$name, tr$intro),   # game 1's intro was the question you said yes to
      sprintf("CHAMPIONS GAUNTLET, game %d of %d: %s. First to %d.", k, length(CH_GAUNTLET), tr$name, tr$target),
      if (identical(CH_GAUNTLET[k], "ch_echo") && ch_brain_on())
        "Echo picks every move with the brain it trained by playing itself. Same moves and same rules as you.")
  }

  # The crowd: on for every game in the arena
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    on <- isTRUE(rv$stage == "battle") && identical(rv$map, CH_ARENA)
    session$userData$ch_crowd <- if (on) list(target = rv$target %||% 11, last = "quiet") else NULL
    if (on) rv$log <- c(rv$log, "Summit Arena is packed. When it's close, the crowd gets loud and every shot gets harder, for both sides.")
  })

  # Game 1: saying yes to Splash in the hall
  ch_act <- reactiveVal(NULL)
  observeEvent(input$choice_yes, {
    t <- rv$pending_trainer
    if (identical(rv$dlg_action, "trainer") && identical(t, CH_GAUNTLET[1]) && identical(rv$map, CH_HALL)) {
      ch_mark(t); ch_act("start")
    } else ch_act(NULL)
  }, priority = 20)
  observeEvent(input$choice_yes, {
    act <- ch_act(); ch_act(NULL)
    if (!identical(act, "start") || !identical(rv$stage, "battle")) return()
    rv$log <- c(rv$log, ch_header(1))
  }, priority = -10)

  # After each game: the next one walks out, or the gauntlet starts over, or a new Champion
  observeEvent(input$to_town_after, {
    id <- rv$opponent_id
    if (is.null(id) || !(id %in% CH_GAUNTLET) || is.null(rv$player)) return()
    k <- match(id, CH_GAUNTLET)
    p <- rv$player
    p$beaten <- setdiff(p$beaten %||% character(0), CH_GAUNTLET)   # the gauntlet is run in one go, every time
    if (!identical(rv$winner, "player")) {
      rv$player <- p; save_game(p)   # the lose line already says it starts over
      return()
    }
    if (k < length(CH_GAUNTLET)) {
      rv$player <- p
      nx <- CH_GAUNTLET[k + 1]
      ch_mark(nx)
      start_battle(TRAINERS[[nx]]$name, id = nx)
      rv$log <- c(rv$log, ch_header(k + 1))
      return()
    }
    # A new Champion
    p$ch_champion <- (p$ch_champion %||% 0) + 1
    p$ch_titles   <- (p$ch_titles %||% 0) + 1
    p$coins <- (p$coins %||% 0) + CH_PRIZE
    rv$player <- p; save_game(p)
    rv$dialog <- sprintf("Champion Echo: You're the Champion now. Splash will run the gauntlet back any time you want to defend the title. (+%d coins, you have %d)",
                         CH_PRIZE, p$coins)
    ch_show_credits(p)
  }, priority = -10)

  # Old saves or a closed browser mid-gauntlet: nobody stays "beaten" in the gauntlet
  observeEvent(rv$stage, {
    p <- rv$player
    if (!identical(rv$stage, "town") || is.null(p) || !any(CH_GAUNTLET %in% (p$beaten %||% character(0)))) return()
    p$beaten <- setdiff(p$beaten, CH_GAUNTLET)
    rv$player <- p
  }, priority = -20)

  # Walking into the hall without all three badges
  observeEvent(rv$map, {
    if (!identical(rv$map, CH_HALL) || is.null(rv$player) || !is.null(rv$dlg_action)) return()
    have <- sum(CH_ALL_BADGES %in% (rv$player$badges %||% character(0)))
    extra <- if (have < length(CH_ALL_BADGES))
      sprintf("You have %d of %d badges. The gauntlet needs all three.", have, length(CH_ALL_BADGES))
    else if ((rv$player$ch_champion %||% 0) > 0) "The banners have your name on them now, Champion."
    if (length(extra)) rv$dialog <- paste(c(if (nzchar(rv$dialog %||% "")) rv$dialog, extra), collapse = " ")
  }, ignoreInit = TRUE)
}
