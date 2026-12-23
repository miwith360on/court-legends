# ============================================================
# Court Legends  -  Route 3: the lakeside boardwalk (its own module)
#
# The "under construction" route south of Riverside is open. Walk out of
# Riverside's bottom exit and you're on a boardwalk along the lake.
#
#   - Lakeside Training Gym: Coach Lab drills and a full court in one
#     building. Step on the Coach lab door inside for drills, or play
#     Gym Rat Gia on the court. Gym hours like the other gyms
#     (8 AM to 10 PM), and it stays open in the rain.
#   - The pier court: a court out on the lake. Wind off the water makes
#     threes drift. Each game there gets a wind (Breezy, Gusty or
#     Whipping) that makes every three, yours and the CPU's, 3%, 6% or 9%
#     harder, and the play-by-play says when a gust pushed one wide.
#     Pier Pro Pearl plays there. Rain closes the pier court.
#   - Wild creatures, Lv 12 to 18: Box Out, Slidewing and Twisterhoop in
#     the daytime. At night (8 PM to 6 AM) the pier lights come on, the
#     day creatures sleep, and Nightswipe comes out by the water.
#     Your level decides where in 12 to 18 they land. Past Lv 10 the CPU
#     evolves by the same rule as you (evolutions.R), so they show up as
#     Crate Keeper, Glidewing, Cyclonehoop and Duskswipe.
#   - The Boardwalk Crew: three trainers lined up along the boardwalk
#     (Skater Sid, Kite Kai, Lifeguard Lou). Walk in front of them and
#     they call you out.
#   - The bridge: Toll Bridge Tess stands on the only bridge over the
#     inlet. Beat her to cross (first to 15). After that she steps aside.
#   - Bait Shop Bea's dock stand sells one item that no shop sells: the
#     Lake Windbreaker (+2 shooting, +2 speed, +2 defense, for good,
#     450 coins, one per coach). Like all gear, it belongs to the coach
#     and moves to whoever is active.
#   - The bottom exit is Route 4, still being built.
#
# Same rules for everyone: the wind hits the CPU's threes exactly like
# yours, and the CPU's shot picking sees the same numbers. Wild levels and
# trainer bonuses work like the other routes, only higher.
#
# How it plugs in: this file adds the route3 and r3gym maps and opens
# Riverside's bottom exit. It wraps make_cpu() (wild levels), make_chance()
# and resolve_possession() (pier wind), coach_bonus() (the windbreaker),
# render_map() (planks, lamps, the dock stand), and these helpers from
# other modules: lw_wild_kind(), lw_grass_line(), lw_trainer_closed() and
# lw_map_svg() from living_world.R, rt_talk_at() and rt_map_svg() from
# roaming_trainers.R. r3_server() handles the dock stand, the wind and the
# lines when you walk in. Take this file away and Route 3 is "under
# construction" again.
#
# Needs: living_world.R for night, rain and gym hours, roaming_trainers.R
# for Tess on the bridge and Bea's stand (without it Tess isn't there and
# Bea only talks), new_creatures.R for the four creatures (without it the
# grass has the usual creatures).
#
# Test on your laptop:
#   options(cl_test_clock = "23:30")    # night: pier lights, Nightswipe, gym closed
#   options(cl_test_clock = "14:00")    # day: Box Out, Slidewing, Twisterhoop
#   options(cl_test_weather = "rain")   # the pier court closes
#   options(cl_test_clock = NULL, cl_test_weather = NULL)   # back to real time
# ============================================================

R3_MAP   <- "route3"
R3_GYM   <- "r3gym"
R3_NAME  <- "Route 3"
R3_LEVELS <- c(12, 18)                                    # wild creature levels
R3_DAY_KINDS   <- c("Box Out", "Slidewing", "Twisterhoop")
R3_NIGHT_KINDS <- c("Nightswipe")
R3_WIND <- list(list(name = "Breezy",   edge = -0.03, odds = 0.40),
                list(name = "Gusty",    edge = -0.06, odds = 0.40),
                list(name = "Whipping", edge = -0.09, odds = 0.20))
R3_GUST_NOTE <- 0.5                                       # how often a missed three gets a wind note
R3_JACKET <- list(name = "Lake Windbreaker", price = 450, amt = 2)
R3_BRIDGE      <- c(11, 14)                               # where Tess stands until you beat her
R3_BRIDGE_SIDE <- c(9, 13)                                # where she stands after
R3_VENDOR <- "%"
R3_PIER   <- ";"
R3_TESS   <- "!"
R3_PLANK  <- "#a77b4f"
R3_LAMPS  <- list(c(5, 16), c(8, 16), c(3, 13), c(8, 13))  # lamp posts on the pier and boardwalk

# ---- The maps ------------------------------------------------------------
# =  boardwalk and bridge planks    :  pier court    ;  Pier Pro Pearl
# M, d  the training gym and its door    0 @ &  the Boardwalk Crew
# %  Bait Shop Bea    W  the lake and the inlet    B  Route 4 (not open yet)
ROUTE3 <- c(
  "TTTTTTTTTUUTTTTTTTTT",
  "T.MMMMM..####==WWWWW",
  "T.MMMMM..##..==WWWWW",
  "T.MMMMM..##..=0WWWWW",
  "T.MMdMM..##.g==W::::",
  "Tggg.....##.g===::;:",
  "Tggg.....##.g=@W::::",
  "Tggg.....##.g==W::::",
  "T........##..==WWWWW",
  "T..ggggg.####=&WWWWW",
  "WWWWWWWWWWWWW=WWWWWW",
  "WWWWWWWWWWWWW=WWWWWW",
  "T..gggg..#####.WWWWW",
  "T..gggg..##.%.WWWWWW",
  "T..gggg..##....WWWWW",
  "TTTTTTTTTBBTTTTTTTTT"
)
# Inside: the Coach lab in the corner, the rest is a full court.
R3GYM <- c(
  "ZZZZZZZZZZZZZZZZZZZZ",
  "ZLLLLwwwwwwwwwQQQQQZ",
  "ZLLLLwwwwwwwwwQQQQQZ",
  "ZLlLLwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "Zwwwwwwwwwwwwww_wwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZwwwwwwwwwwwwwwwwwwZ",
  "ZZZZZZZZZOOZZZZZZZZZ"
)

R3_ON_MAP <- local({
  ok <- !is.null(MAPS$riverside) && is.null(MAPS[[R3_MAP]]) &&
        all(nchar(ROUTE3) == 20) && all(nchar(R3GYM) == 20) &&
        !any(c("M", "d", ":", R3_PIER, R3_VENDOR, "0", "@", "&", "_", R3_TESS) %in%
             c(names(TRAINERS), names(NPCS), names(buildings), DOORS))
  ok
})

if (R3_ON_MAP) {
  buildings$M <- list(door = "d", roof = "#2b7a8c", label = "Training Gym", wall = "#e8efe9")
  DOORS    <- unlist(lapply(buildings, `[[`, "door"))
  WALKABLE <- unique(c(WALKABLE, "d", ":"))

  MAPS[[R3_MAP]] <- list(m = to_matrix(ROUTE3), name = R3_NAME, wild_bonus = 2,
                         ground = "#8fd07c", path = "#e8d6a0", exit = "#c9b27a",
                         courts = list(list(chars = c(":", R3_PIER), line = "#ffffff", rim = "#f28c28")),
                         signs  = list(U = "Riverside", B = "Route 4"),
                         exits  = list(U = list(to = "riverside", row = 14),
                                       B = list(blocked = "Route 4, the road to Champions City, is still being built. Come back soon!"),
                                       d = list(to = R3_GYM, row = 12, col = 10,
                                                msg = "Lakeside Training Gym. Coach Lab drills in the corner, a full court for the rest. Gym Rat Gia is always here.")))
  MAPS[[R3_GYM]] <- list(m = to_matrix(R3GYM), name = "Lakeside Training Gym",
                         ground = "#d8b27a", path = "#d8b27a", exit = "#2b7a8c", floor = "#d8b27a",
                         courts = list(list(box = c(5, 12, 2, 19), line = "#ffffff", rim = "#f28c28")),
                         signs  = list(O = "Exit"),
                         exits  = list(O = list(to = R3_MAP, row = 6, col = 5)))

  # Riverside's bottom exit: open now
  MAPS$riverside$exits$R <- list(to = R3_MAP, row = 2,
                                 msg = "Route 3. A boardwalk along the lake. The Boardwalk Crew runs this stretch, and nobody crosses the bridge without beating Tess.")

  # People
  TRAINERS[["0"]] <- list(name = "Skater Sid", jersey = "#7fb3e0", bg = R3_PLANK, dir = c(0, -1), bonus = 2,
                          kind = "Slidewing", style = "speed",
                          intro = "Boardwalk Crew! I skate this strip every day. You're on our planks now.",
                          win = "Slid right past me. Kai's next, and Kai doesn't miss.",
                          lose = "Too slow for the boardwalk! The grass out here is no joke, go level up.")
  TRAINERS[["@"]] <- list(name = "Kite Kai", jersey = "#d4537e", bg = R3_PLANK, dir = c(0, -1), bonus = 2,
                          kind = "Twisterhoop", style = "shooter",
                          intro = "Boardwalk Crew! I fly kites off this dock. I know which way the wind blows, do you?",
                          win = "Okay, you read the wind. Lou's at the end, and Lou never leaves the post.",
                          lose = "Blown away! Watch the wind out here.")
  TRAINERS[["&"]] <- list(name = "Lifeguard Lou", jersey = "#ffd166", bg = R3_PLANK, dir = c(0, -1), bonus = 2,
                          kind = "Box Out",
                          intro = "Boardwalk Crew! Lifeguard on duty. Nothing gets past my post, and nothing gets a rebound either.",
                          win = "You out-boarded me. Tess is on the bridge. She makes everybody pay the toll.",
                          lose = "Boxed out! Crash the glass harder next time.")
  TRAINERS[[R3_PIER]] <- list(name = "Pier Pro Pearl", jersey = "#1d9e75", bg = R3_PLANK, dir = NULL, bonus = 2,
                              kind = "Blazehoop", style = "shooter",
                              intro = "Welcome to the pier court. The wind off the lake moves every three. I learned to live with it. Can you?",
                              win = "You beat me on my own pier. The wind didn't even matter.",
                              lose = "The wind's my sixth man. Take shots it can't push around.")
  TRAINERS[[R3_TESS]] <- list(name = "Toll Bridge Tess", jersey = "#b07acc", bg = R3_PLANK, dir = NULL, bonus = 3,
                              kind = "Twisterhoop", style = "speed", target = 15,
                              intro = "Toll Bridge Tess: This is the only bridge over the inlet, and the toll is a game. First to 15. Win and it's open.",
                              win = "Toll Bridge Tess: Toll paid. The bridge is yours. Route 4 is past Bea's stand.",
                              lose = "Toll Bridge Tess: No toll, no bridge. Come back stronger.")
  TRAINERS[["_"]] <- list(name = "Gym Rat Gia", jersey = "#2b7a8c", bg = "#d8b27a", dir = c(0, -1), bonus = 2,
                          kind = "Dunkadon",
                          intro = "First one in, last one out. Want to run a full-court game?",
                          win = "Good run. Hit the Coach lab in the corner and keep getting better.",
                          lose = "That's why I live in here. Run some drills and come back.")
  NPCS[[R3_VENDOR]] <- list(name = "Bait Shop Bea", jersey = "#f28c28", bg = "#8fd07c",
                            text = sprintf("Bait Shop Bea: Bait, ice, and one jacket you won't find in any shop: the %s, %d coins.",
                                           R3_JACKET$name, R3_JACKET$price))
  PERSON_CHARS <- c("N", names(TRAINERS), names(NPCS))

  # Blur's line after you have the badge
  if (!is.null(TRAINERS$K))
    TRAINERS$K$after <- "Blur: Still can't believe you kept up with me. Route 3 is open, out the bottom of town."

  # Outdoors: night, rain and closed courts. The gym keeps gym hours and stays dry.
  if (exists("LW_OUTDOORS"))    LW_OUTDOORS    <- unique(c(LW_OUTDOORS, R3_MAP))
  if (exists("LW_GYM_MAPS"))    LW_GYM_MAPS    <- unique(c(LW_GYM_MAPS, R3_GYM))
  if (exists("CT_INDOOR_MAPS")) CT_INDOOR_MAPS <- unique(c(CT_INDOOR_MAPS, R3_GYM))

  # The windbreaker belongs to the coach, like gear
  COACH_FIELDS <- unique(c(COACH_FIELDS, "r3_jacket"))
}

# ---- Who's awake on Route 3 ------------------------------------------------
r3_here <- function(rv) R3_ON_MAP && identical(rv$map, R3_MAP)
r3_night <- function(rv) isTRUE(lw_call("lw_is_night", FALSE, rv))
r3_rain  <- function(rv) isTRUE(lw_call("lw_raining", FALSE, rv))
r3_kinds <- function(rv) {
  k <- if (r3_night(rv)) R3_NIGHT_KINDS else R3_DAY_KINDS
  k[k %in% names(species)]
}

# Wild creatures here: the route's own creatures, Lv 12 to 18
if (R3_ON_MAP && exists("lw_wild_kind", mode = "function") && !isTRUE(attr(lw_wild_kind, "r3_wrapped"))) {
  r3_base_wild_kind <- lw_wild_kind
  lw_wild_kind <- function(rv) {
    if (!isTRUE(tryCatch(r3_here(rv), error = function(e) FALSE))) return(r3_base_wild_kind(rv))
    k <- tryCatch(r3_kinds(rv), error = function(e) character(0))
    if (!length(k)) return(r3_base_wild_kind(rv))
    pick <- k[sample.int(length(k), 1)]
    s <- shiny::getDefaultReactiveDomain()
    if (!is.null(s)) s$userData$r3_wild <- list(kind = pick, at = Sys.time(), level = rv$player$level %||% 1)
    pick
  }
  attr(lw_wild_kind, "r3_wrapped") <- TRUE
}

# The level of a wild creature on Route 3: your level give or take, kept in 12 to 18
r3_wild_level <- function(base) {
  lv <- base + sample(c(-1, 0, 1, 2), 1)
  max(R3_LEVELS[1], min(R3_LEVELS[2], lv))
}

if (R3_ON_MAP && !isTRUE(attr(make_cpu, "r3_wrapped"))) {
  r3_base_make_cpu <- make_cpu
  make_cpu <- function(level, kind = NULL, ...) {
    k <- kind                 # works out the kind first, so a Route 3 wild pick is known
    s <- shiny::getDefaultReactiveDomain()
    w <- if (is.null(s)) NULL else s$userData$r3_wild
    if (!is.null(w) && identical(w$kind, k) &&
        as.numeric(difftime(Sys.time(), w$at, units = "secs")) < 5) {
      s$userData$r3_wild <- NULL
      level <- r3_wild_level(w$level)
    }
    r3_base_make_cpu(level, kind = k, ...)
  }
  attr(make_cpu, "r3_wrapped") <- TRUE
}

# Sleeping creatures in the grass name the ones that live here
if (R3_ON_MAP && exists("lw_grass_line", mode = "function") && !isTRUE(attr(lw_grass_line, "r3_wrapped"))) {
  r3_base_grass_line <- lw_grass_line
  lw_grass_line <- function(rv) {
    if (!isTRUE(tryCatch(r3_here(rv), error = function(e) FALSE))) return(r3_base_grass_line(rv))
    if (runif(1) >= 0.04) return(NULL)
    if (r3_night(rv)) {
      k <- R3_DAY_KINDS[R3_DAY_KINDS %in% names(species)]
      if (!length(k)) return(NULL)
      sprintf("A %s is asleep in the reeds. Day creatures sleep until 6 AM.", k[sample.int(length(k), 1)])
    } else if ("Nightswipe" %in% names(species)) {
      "Fox tracks in the mud by the water. Nightswipe sleeps until 8 PM."
    } else NULL
  }
  attr(lw_grass_line, "r3_wrapped") <- TRUE
}

# Rain closes the pier court
r3_pier_closed <- function(rv) R3_ON_MAP && identical(rv$map, R3_MAP) && r3_rain(rv)
if (R3_ON_MAP && exists("lw_trainer_closed", mode = "function") && !isTRUE(attr(lw_trainer_closed, "r3_wrapped"))) {
  r3_base_trainer_closed <- lw_trainer_closed
  lw_trainer_closed <- function(rv, t) {
    if (identical(t, R3_PIER) && isTRUE(tryCatch(r3_pier_closed(rv), error = function(e) FALSE)))
      return("Pier Pro Pearl: Rain on the lake closes the pier court. Wet planks and a wet ball? No way. Come back when it clears.")
    r3_base_trainer_closed(rv, t)
  }
  attr(lw_trainer_closed, "r3_wrapped") <- TRUE
}

# ---- The pier wind ---------------------------------------------------------
r3_wind_now <- function() {
  s <- shiny::getDefaultReactiveDomain()
  if (is.null(s)) return(NULL)
  s$userData$r3_wind
}
r3_is_three <- function(move) (move$pts %||% 0) >= 3 && identical(move$stat, "shooting")
r3_pick_wind <- function() {
  odds <- vapply(R3_WIND, `[[`, numeric(1), "odds")
  R3_WIND[[sample.int(length(R3_WIND), 1, prob = odds)]]
}

if (R3_ON_MAP && !isTRUE(attr(make_chance, "r3_wrapped"))) {
  r3_base_chance <- make_chance
  make_chance <- function(attacker, defender, move) {
    ch <- r3_base_chance(attacker, defender, move)
    w <- tryCatch(r3_wind_now(), error = function(e) NULL)
    if (!is.null(w) && isTRUE(tryCatch(r3_is_three(move), error = function(e) FALSE))) ch <- ch + w$edge
    ch
  }
  attr(make_chance, "r3_wrapped") <- TRUE
}

# The move a possession runs (a learned move, a signature or a starting move)
r3_move_of <- function(att, off_move) {
  if (identical(off_move, "Sig")) return(sig_moves[[kind_of(att)]])
  lo_call("lo_move", NULL, off_move) %||% moves[[off_move]]
}

if (R3_ON_MAP && !isTRUE(attr(resolve_possession, "r3_wrapped"))) {
  r3_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- r3_base_possession(att, def, off_move, def_move)
    tryCatch({
      w <- r3_wind_now()
      if (!is.null(w) && identical(r$made, FALSE) && !isTRUE(r$stolen) &&
          r3_is_three(r3_move_of(att, off_move)) && runif(1) < R3_GUST_NOTE)
        r$msg <- paste(r$msg, "(A gust off the lake pushed it wide.)")
    }, error = function(e) NULL)
    r
  }
  attr(resolve_possession, "r3_wrapped") <- TRUE
}

# ---- The Lake Windbreaker --------------------------------------------------
if (R3_ON_MAP && !isTRUE(attr(coach_bonus, "r3_wrapped"))) {
  r3_base_coach_bonus <- coach_bonus
  coach_bonus <- function(p) {
    b <- r3_base_coach_bonus(p)
    if (isTRUE(p$r3_jacket)) for (st in c("shooting", "speed", "defense")) b[[st]] <- b[[st]] + R3_JACKET$amt
    b
  }
  attr(coach_bonus, "r3_wrapped") <- TRUE
}

r3_vendor_pos <- function() {
  idx <- which(MAPS[[R3_MAP]]$m == R3_VENDOR, arr.ind = TRUE)
  if (nrow(idx)) c(idx[1, 1], idx[1, 2]) else c(NA, NA)
}

r3_vendor_talk <- function(rv, say) {
  p <- rv$player
  it <- R3_JACKET
  if (isTRUE(p$r3_jacket)) {
    say(sprintf("Bait Shop Bea: That %s looks good on you. Only one per coach, and you've got yours.", it$name))
  } else if ((p$coins %||% 0) < it$price) {
    say(sprintf("Bait Shop Bea: The %s: +%d shooting, +%d speed and +%d defense, for good. %d coins, and you've got %d. Come back when you've got it.",
                it$name, it$amt, it$amt, it$amt, it$price, p$coins %||% 0))
  } else {
    say(sprintf("Bait Shop Bea: The %s, made right here on the dock. +%d shooting, +%d speed and +%d defense, for good, and it moves to whoever is active. %d coins. Want it?",
                it$name, it$amt, it$amt, it$amt, it$price), "r3_buy")
  }
}

r3_buy <- function(p) {
  it <- R3_JACKET
  if (is.null(p) || isTRUE(p$r3_jacket) || (p$coins %||% 0) < it$price) return(NULL)
  p$coins <- p$coins - it$price
  for (st in c("shooting", "speed", "defense")) p[[st]] <- p[[st]] + it$amt
  p$r3_jacket <- TRUE
  p
}

# ---- Toll Bridge Tess and Bea's stand (on top of roaming_trainers.R) -------
r3_tess_beaten <- function(rv) R3_TESS %in% (rv$player$beaten %||% character(0))
r3_tess_pos <- function(rv) if (r3_tess_beaten(rv)) R3_BRIDGE_SIDE else R3_BRIDGE

if (R3_ON_MAP && exists("rt_talk_at", mode = "function") && !isTRUE(attr(rt_talk_at, "r3_wrapped"))) {
  r3_base_talk_at <- rt_talk_at
  rt_talk_at <- function(rv, pos, say) {
    if (!is.null(rv$player) && identical(rv$map, R3_MAP)) {
      handled <- tryCatch({
        if (all(pos == r3_tess_pos(rv))) {
          tr <- TRAINERS[[R3_TESS]]
          if (r3_tess_beaten(rv)) say(tr$win)
          else { rv$pending_trainer <- R3_TESS; say(tr$intro, "trainer") }
          TRUE
        } else if (all(pos == r3_vendor_pos())) {
          r3_vendor_talk(rv, say)
          TRUE
        } else FALSE
      }, error = function(e) FALSE)
      if (isTRUE(handled)) return(TRUE)
    }
    r3_base_talk_at(rv, pos, say)
  }
  attr(rt_talk_at, "r3_wrapped") <- TRUE
}

r3_person <- function(pos, jersey) {
  cx <- (pos[2] - 0.5) * TS; cy <- (pos[1] - 0.5) * TS
  sprintf('<g shape-rendering="auto" pointer-events="none"><circle cx="%g" cy="%g" r="6" fill="#5b3a29"/><rect x="%g" y="%g" width="14" height="13" rx="3" fill="%s"/></g>',
          cx, cy - 6, cx - 7, cy, jersey)
}

if (R3_ON_MAP && exists("rt_map_svg", mode = "function") && !isTRUE(attr(rt_map_svg, "r3_wrapped"))) {
  r3_base_rt_svg <- rt_map_svg
  rt_map_svg <- function(svg, mk, rv) {
    svg <- r3_base_rt_svg(svg, mk, rv)
    if (!identical(mk, R3_MAP) || is.null(rv$player)) return(svg)
    tryCatch({
      tess <- r3_person(r3_tess_pos(rv), TRAINERS[[R3_TESS]]$jersey)
      sub("</svg>$", paste0(tess, "</svg>"), svg)
    }, error = function(e) svg)
  }
  attr(rt_map_svg, "r3_wrapped") <- TRUE
}

# ---- Drawing ---------------------------------------------------------------
r3_under <- function(svg, extra) {
  k <- regexpr('<g fill="none" stroke="', svg, fixed = TRUE)
  if (k < 0) return(sub("</svg>$", paste0(extra, "</svg>"), svg))
  paste0(substr(svg, 1, k - 1), extra, substr(svg, k, nchar(svg)))
}

r3_plank <- function(i, j, col = R3_PLANK) {
  x <- (j - 1) * TS; y <- (i - 1) * TS
  sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s"/><path d="M%d %d V%d M%d %d V%d" stroke="#6b4a2b" stroke-width="1.5"/>',
          x, y, TS, TS, col, x + 9, y, y + TS, x + 19, y, y + TS)
}

r3_lamp <- function(pos) {
  cx <- (pos[2] - 0.5) * TS; y <- (pos[1] - 1) * TS
  sprintf('<g shape-rendering="auto" pointer-events="none"><rect x="%g" y="%g" width="3" height="18" fill="#3a3f47"/><rect x="%g" y="%g" width="9" height="6" rx="2" fill="#5b616b"/></g>',
          cx + 8, y + 8, cx + 5, y + 3)
}

r3_stand <- function(pos) {
  x <- (pos[2] - 1) * TS; y <- (pos[1] - 1) * TS
  stripes <- paste(vapply(0:3, function(k) sprintf('<rect x="%g" y="%g" width="7" height="6" fill="%s"/>',
                                                    x + k * 7, y, if (k %% 2) "#f2e6d0" else "#e24b4a"), character(1)),
                   collapse = "")
  sprintf('<g shape-rendering="auto" pointer-events="none">%s<rect x="%g" y="%g" width="%d" height="7" fill="#a77b4f" stroke="#6b4a2b" stroke-width="1"/></g>',
          stripes, x, y + TS - 7, TS)
}

r3_draw <- function(svg, mk) {
  if (identical(mk, R3_MAP)) {
    M <- MAPS[[R3_MAP]]$m
    bits <- character(0)
    # The pier court: wet-looking boards under the court lines
    idx <- which(matrix(M %in% c(":", R3_PIER), nrow = nrow(M)), arr.ind = TRUE)
    for (k in seq_len(nrow(idx))) bits <- c(bits, r3_plank(idx[k, 1], idx[k, 2], "#b98c5c"))
    # Planks under the Boardwalk Crew and Pearl
    for (ch in c("0", "@", "&")) {
      p <- which(M == ch, arr.ind = TRUE)
      if (nrow(p)) bits <- c(bits, r3_plank(p[1, 1], p[1, 2]))
    }
    bits <- c(bits, vapply(R3_LAMPS, r3_lamp, character(1)), r3_stand(r3_vendor_pos()))
    return(r3_under(svg, paste(bits, collapse = "")))
  }
  if (identical(mk, R3_GYM)) {
    svg <- gsub('fill="#4a2f1d"', 'fill="#1f5260"', svg, fixed = TRUE)   # lake-blue walls
    M <- MAPS[[R3_GYM]]$m
    txt <- sprintf('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="13" font-family="Segoe UI, sans-serif" font-weight="800" fill="#f2e6d0" letter-spacing="2">LAKESIDE TRAINING GYM</text>',
                   ncol(M) * TS / 2, TS / 2)
    return(r3_under(svg, txt))
  }
  svg
}

if (R3_ON_MAP && !isTRUE(attr(render_map, "r3_wrapped"))) {
  r3_base_render <- render_map
  render_map <- function(mk, pos) {
    svg <- r3_base_render(mk, pos)
    tryCatch(r3_draw(svg, mk), error = function(e) svg)
  }
  attr(render_map, "r3_wrapped") <- TRUE
}

# At night the pier lights come on: drawn over the night tint
r3_lamp_glow <- function(pos) {
  cx <- (pos[2] - 0.5) * TS + 9.5; cy <- (pos[1] - 1) * TS + 6
  sprintf(paste0('<g shape-rendering="auto" pointer-events="none">',
                 '<circle cx="%g" cy="%g" r="18" fill="#ffd98a" opacity="0.22"/>',
                 '<circle cx="%g" cy="%g" r="4.5" fill="#fff1c2"/></g>'), cx, cy, cx, cy)
}

if (R3_ON_MAP && exists("lw_map_svg", mode = "function") && !isTRUE(attr(lw_map_svg, "r3_wrapped"))) {
  r3_base_lw_svg <- lw_map_svg
  lw_map_svg <- function(svg, mk, pos, rv) {
    svg <- r3_base_lw_svg(svg, mk, pos, rv)
    if (!identical(mk, R3_MAP) || !isTRUE(tryCatch(r3_night(rv), error = function(e) FALSE))) return(svg)
    glow <- tryCatch(paste(vapply(R3_LAMPS, r3_lamp_glow, character(1)), collapse = ""), error = function(e) "")
    sub("</svg>$", paste0(glow, "</svg>"), svg)
  }
  attr(lw_map_svg, "r3_wrapped") <- TRUE
}

# ---- Server ----------------------------------------------------------------
r3_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  if (!R3_ON_MAP) return(invisible())

  # The pier wind: picked at tip-off for a game on the pier court
  observeEvent(rv$stage, {
    if (is.null(session)) return()
    on <- isTRUE(rv$stage == "battle") && identical(rv$map, R3_MAP) && identical(rv$opponent_id, R3_PIER)
    session$userData$r3_wind <- NULL
    if (!on) return()
    w <- r3_pick_wind()
    session$userData$r3_wind <- w
    rv$log <- c(sprintf("Pier wind: %s. Every three drifts, yours and theirs (%d%% harder).", w$name, round(-100 * w$edge)),
                rv$log)
  })

  # Walking onto Route 3: what's going on out here right now
  observeEvent(rv$map, {
    if (!identical(rv$map, R3_MAP) || is.null(rv$player) || !is.null(rv$dlg_action)) return()
    extra <- c(if (r3_night(rv)) "The pier lights are on. Something with fox ears is moving in the grass by the water.",
               if (r3_rain(rv)) "Rain on the lake: the pier court is closed.")
    if (length(extra)) rv$dialog <- paste(c(if (nzchar(rv$dialog %||% "")) rv$dialog, extra), collapse = " ")
  }, ignoreInit = TRUE)

  # Bea's stand: Yes buys the windbreaker
  r3_act <- reactiveVal(NULL)
  observeEvent(input$choice_yes, { r3_act(rv$dlg_action) }, priority = 10)
  observeEvent(input$choice_yes, {
    act <- r3_act(); r3_act(NULL)
    if (!identical(act, "r3_buy")) return()
    p <- r3_buy(rv$player)
    if (is.null(p)) { rv$dialog <- "Bait Shop Bea: Hmm, that didn't go through. Come back and try again."; return() }
    rv$player <- p
    save_game(p)
    rv$dialog <- sprintf("Bait Shop Bea: It's yours! The %s. Stay dry out there, coach.", R3_JACKET$name)
  }, priority = -10)
}
