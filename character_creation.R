# ============================================================
# Court Legends  -  Character creation (its own module)
#
# Make your own creature (or load a ready-made one): give it a name, a play
# style (which sets its signature move), a position, a home court and a
# celebration, then spend a pool of stat points. No looks, just stats.
#
# Ways in:
#   - Coach lab, new game: "Create your own" instead of a starter
#   - Coach Center: "Create a creature" adds a Lv 1 rookie to your bench
#   - Coach lab drills (coach_drills.R) unlock a stat reset for a created creature
#
# No stat can start maxed: creation caps sit well under where stats end up.
# Stats keep growing the normal way after that (practice in games, level-ups),
# plus coach lab drills. The AI never uses anything from this file.
#
# app.R sources this file inside tryCatch, so if something in here
# breaks, the rest of the game still runs (the create buttons just hide).
# A custom creature keeps its style in $species and its own name in $name,
# so the battle code finds its signature move through kind_of().
# ============================================================

# Play styles you can pick, and the species each one plays like
CC_STYLES <- c(
  "Shooter"      = "Blazehoop",
  "Big defender" = "Dunkadon",
  "Slasher"      = "Swishtail",
  "All-rounder"  = "Rimrattler",
  "Rebounder"    = "Glasshog",
  "Speedster"    = "Zoomander"
)

# Positions. Each one lets its main stat start a little higher (85 instead of 80).
CC_POSITIONS <- list(
  Guard = list(lead = "speed",    desc = "Runs the offense. Speed can start up to 85."),
  Wing  = list(lead = "shooting", desc = "Scores from the outside. Shooting can start up to 85."),
  Big   = list(lead = "defense",  desc = "Owns the paint. Defense can start up to 85.")
)
CC_STYLE_POS <- c("Shooter" = "Wing", "Big defender" = "Big", "Slasher" = "Guard",
                  "All-rounder" = "Wing", "Rebounder" = "Big", "Speedster" = "Guard")

# Every stat starts at the floor. Each point is +1 shooting, speed or
# defense, or +2 max stamina. 60 points lands a creature right in line
# with the starters (they're worth 50 to 70 points on the same scale).
# Starting caps: 80 (85 for your position's main stat), stamina 130.
# Nothing can start maxed out; stats grow past these by playing.
CC_FLOOR   <- list(shooting = 50, speed = 50, defense = 50, stamina = 90)
CC_CAP     <- list(shooting = 80, speed = 80, defense = 80, stamina = 130)
CC_LEAD_CAP <- 85
CC_STEP    <- list(shooting = 1,  speed = 1,  defense = 1,  stamina = 2)
CC_POOL    <- 60
CC_NAME_MAX <- 16
CC_STAT_INFO <- list(
  shooting = list(label = "Shooting", short = "SHT", tip = "Jumpers, threes, most signature shots"),
  speed    = list(label = "Speed",    short = "SPD", tip = "Drives, steals, protecting the ball"),
  defense  = list(label = "Defense",  short = "DEF", tip = "Every shot against you, plus rebounds"),
  stamina  = list(label = "Max stamina", short = "STA", tip = "How long you can go before you're gassed")
)
CC_TEST_DEF <- 65   # the "average defender" used for the shot preview

# Home courts (just for show: the crowd gets loud when you play there)
CC_HOMES <- list(
  "Rookie Town"   = c("town"),
  "Blacktop City" = c("city", "gym"),
  "Riverside"     = c("riverside", "gym2")
)
# Celebrations shown after a win (just for show)
CC_CELEBRATIONS <- c(
  "Ice-cold stare"   = "%s gives the crowd an ice-cold stare.",
  "Shimmy"           = "%s hits the shimmy on the way back up the court.",
  "Finger guns"      = "%s fires off the finger guns.",
  "Mic drop"         = "%s drops the invisible mic.",
  "Salute the crowd" = "%s salutes the crowd.",
  "Static shock"     = "%s shakes out the static and the whole bench jumps."
)

# Ready-made creatures you can load on the create screen, then tweak or keep.
# Each one spends exactly the 60-point pool, under the caps (nothing maxed).
CC_PRESETS <- list(
  northern_static = list(
    name = "Northern Static", style = "Slasher", pos = "Guard", by = "Claude's pick",
    home = "Blacktop City", cel = "Static shock",
    desc = "A crafty playmaker: quick hands, sneaky steals, and an Ankle Breaker crossover.",
    # speed drives the steal math (and makes them hard to strip), so it gets the most points
    stats = list(shooting = 64, speed = 80, defense = 62, stamina = 98)),
  frostbite = list(
    name = "Frostbite", style = "Big defender", pos = "Big", by = "Claude's pick",
    home = "Riverside", cel = "Ice-cold stare",
    desc = "A lockdown defender who freezes scorers, quick enough to jump passing lanes.",
    # defense for every shot against him and rebounds, speed for steals
    stats = list(shooting = 52, speed = 70, defense = 80, stamina = 106))
)

# ---- Stat math -------------------------------------------------------
# Caps for a position: 80 each, 85 for the position's main stat, stamina 130
cc_caps <- function(pos = NULL) {
  caps <- CC_CAP
  lead <- CC_POSITIONS[[pos %||% ""]]$lead
  if (!is.null(lead)) caps[[lead]] <- CC_LEAD_CAP
  caps
}

cc_spent_on <- function(st, k) (st[[k]] - CC_FLOOR[[k]]) / CC_STEP[[k]]
cc_spent <- function(st) sum(vapply(names(CC_FLOOR), function(k) cc_spent_on(st, k), numeric(1)))
cc_left <- function(st) CC_POOL - cc_spent(st)

# Change one stat by n points, staying inside the floor, the cap and the pool
cc_adjust <- function(st, key, n, pos = NULL) {
  if (!(key %in% names(CC_FLOOR)) || !is.numeric(n) || is.na(n)) return(st)
  caps <- cc_caps(pos)
  if (n > 0) n <- max(0, min(n, cc_left(st), (caps[[key]] - st[[key]]) / CC_STEP[[key]]))
  if (n < 0) n <- max(n, -(st[[key]] - CC_FLOOR[[key]]) / CC_STEP[[key]])
  st[[key]] <- st[[key]] + n * CC_STEP[[key]]
  st
}

# Pull any stat that's over its cap (after a position change) back down.
# The freed points go back into the pool.
cc_fit <- function(st, pos = NULL) {
  caps <- cc_caps(pos)
  for (k in names(CC_FLOOR)) {
    v <- st[[k]] %||% CC_FLOOR[[k]]
    v <- max(CC_FLOOR[[k]], min(caps[[k]], v))
    st[[k]] <- CC_FLOOR[[k]] + CC_STEP[[k]] * floor((v - CC_FLOOR[[k]]) / CC_STEP[[k]])
  }
  while (cc_left(st) < 0) {         # an old build with too many points: trim the biggest
    ks <- Filter(function(k) cc_spent_on(st, k) > 0, names(st))
    k  <- ks[which.max(vapply(ks, function(k) cc_spent_on(st, k), numeric(1)))]
    st <- cc_adjust(st, k, -1, pos)
  }
  st[names(CC_FLOOR)]
}

# Spread the pool evenly: 15 points in each stat
cc_even <- function(pos = NULL) {
  st <- CC_FLOOR
  for (k in names(st)) st <- cc_adjust(st, k, CC_POOL / length(CC_FLOOR), pos)
  st
}

# A starting spread that fits the style, so the screen opens on something playable:
# the species' own stats, then trimmed or topped up to spend exactly the pool
cc_suggest <- function(style, pos = NULL) {
  style <- if (!is.null(style) && style %in% names(CC_STYLES)) style else "Shooter"
  pos   <- pos %||% CC_STYLE_POS[[style]]
  sp <- species[[CC_STYLES[[style]]]]
  caps <- cc_caps(pos)
  st <- CC_FLOOR
  for (k in names(st)) {
    v <- max(CC_FLOOR[[k]], min(caps[[k]], sp[[k]]))
    st[[k]] <- CC_FLOOR[[k]] + CC_STEP[[k]] * round((v - CC_FLOOR[[k]]) / CC_STEP[[k]])
  }
  while (cc_left(st) < 0) {        # too much: take from the stat it cares about least
    ks <- Filter(function(k) cc_spent_on(st, k) > 0, names(st))
    k  <- ks[which.min(vapply(ks, function(k) cc_spent_on(st, k), numeric(1)))]
    st <- cc_adjust(st, k, -1, pos)
  }
  while (cc_left(st) > 0) {        # points left: put them into its best stat that has room
    ks <- Filter(function(k) st[[k]] < caps[[k]], names(st))
    if (!length(ks)) break
    k  <- ks[which.max(vapply(ks, function(k) cc_spent_on(st, k), numeric(1)))]
    st <- cc_adjust(st, k, 1, pos)
  }
  st
}

# ---- Build tips (shown while you spend points) -----------------------
cc_tips <- function(st, style = "Shooter", pos = NULL) {
  style <- if (!is.null(style) && style %in% names(CC_STYLES)) style else "Shooter"
  pos <- pos %||% CC_STYLE_POS[[style]]
  sg  <- sig_moves[[CC_STYLES[[style]]]]
  sp  <- vapply(names(CC_FLOOR), function(k) cc_spent_on(st, k), numeric(1))
  lab <- function(k) tolower(CC_STAT_INFO[[k]]$label)
  tips <- character(0)
  if (!is.null(sg) && sp[[sg$stat]] < 15)
    tips <- c(tips, sprintf("%s runs on %s. Put more there and it lands more often.", sg$name, lab(sg$stat)))
  lead <- CC_POSITIONS[[pos]]$lead
  if (!is.null(lead) && sp[[lead]] < 10)
    tips <- c(tips, sprintf("%ss usually lean on %s, and it can start as high as %d here.", pos, lab(lead), CC_LEAD_CAP))
  if (st$defense <= CC_FLOOR$defense)
    tips <- c(tips, "Defense at the floor makes every shot against you easier. Even 10 points helps.")
  if (style %in% c("Slasher", "Speedster") && sp[["stamina"]] < 4)
    tips <- c(tips, "Drives burn stamina. A few points in stamina keeps you fresh late in games.")
  top <- max(sp); low <- names(sp)[sp == 0]
  if (top >= 30 && length(low) >= 2)
    tips <- c(tips, sprintf("You're stacking %s and leaving %s at the floor, so opponents will pick on that.",
                            lab(names(sp)[which.max(sp)]), paste(vapply(low, lab, ""), collapse = " and ")))
  if (cc_left(st) == 0 && top <= 18 && min(sp) >= 12)
    tips <- c(tips, "An even spread is safe but has no strength. Leaning into one stat makes your style stand out.")
  if (!length(tips)) tips <- "This build fits your style. Every stat keeps growing as you play and practice."
  head(tips, 2)
}

# Returns NULL when the name is fine, or the reason it isn't
cc_name_problem <- function(nm, taken = character(0)) {
  nm <- trimws(nm %||% "")
  if (!nzchar(nm)) return("Give your creature a name.")
  if (nchar(nm) > CC_NAME_MAX) return(sprintf("Names can be up to %d characters.", CC_NAME_MAX))
  if (!grepl("^[A-Za-z0-9][A-Za-z0-9 .'-]*$", nm)) return("Use letters, numbers, spaces, dots, dashes or apostrophes.")
  if (tolower(nm) %in% tolower(taken)) return("Someone on your squad already has that name.")
  NULL
}

# Names already on this coach's squad
cc_taken_names <- function(p) {
  if (is.null(p)) return(character(0))
  c(p$name, vapply(p$bench %||% list(), function(cr) as.character(cr$name %||% ""), ""))
}

cc_pick <- function(x, choices, default) if (!is.null(x) && length(x) == 1 && x %in% choices) x else default

# Build the creature. Same shape as new_creature(), plus species, base, custom and its picks.
cc_build <- function(nm, style, st, pos = NULL, home = NULL, cel = NULL) {
  sp <- CC_STYLES[[style]]
  pos <- cc_pick(pos, names(CC_POSITIONS), CC_STYLE_POS[[style]])
  st <- cc_fit(st, pos)
  cr <- new_creature(sp)
  cr$name    <- trimws(nm)
  cr$species <- sp
  cr$custom  <- TRUE
  cr$shooting <- st$shooting; cr$speed <- st$speed; cr$defense <- st$defense
  cr$max_stamina <- st$stamina; cr$stamina <- st$stamina
  cr$base <- list(shooting = st$shooting, speed = st$speed, defense = st$defense, stamina = st$stamina)
  cr$cc_position    <- pos
  cr$cc_home        <- cc_pick(home, names(CC_HOMES), names(CC_HOMES)[1])
  cr$cc_celebration <- cc_pick(cel, names(CC_CELEBRATIONS), names(CC_CELEBRATIONS)[1])
  cr
}

# Put a new creature on the coach's bench (it plays as a Lv 1 rookie)
cc_add_to_squad <- function(p, cr) {
  for (f in COACH_FIELDS) cr[[f]] <- NULL
  p$bench[[length(p$bench %||% list()) + 1]] <- cr
  p
}
cc_squad_has_room <- function(p) !is.null(p) && length(p$bench %||% list()) + 1 < SQUAD_MAX

# ---- Squad helpers (slot 0 = the active creature, 1.. = bench) --------
cc_get <- function(p, i) if (identical(as.integer(i), 0L)) p else p$bench[[i]]
cc_set <- function(p, i, cr) {
  if (identical(as.integer(i), 0L)) { for (f in COACH_FIELDS) cr[[f]] <- p[[f]]; return(cr) }
  p$bench[[i]] <- cr; p
}
cc_valid_slot <- function(p, i) {
  i <- suppressWarnings(as.integer(i))
  !is.null(p) && length(i) == 1 && !is.na(i) && i >= 0 && i <= length(p$bench %||% list())
}

# A stat reset unlocks after two coach lab drills since the last reset:
# one offense, one defense. The drills live in coach_drills.R, which counts
# them on the creature as cd_off and cd_def.
cc_reset_ready <- function(cr) isTRUE(cr$custom) && !is.null(cr$base) &&
  (cr$cd_off %||% 0) >= 1 && (cr$cd_def %||% 0) >= 1

# Re-spend the 60 creation points. Everything earned since (levels, practice,
# gear) stays: only the starting spread moves, and it stays under the caps.
cc_apply_respec <- function(p, i, st, pos = NULL, home = NULL, cel = NULL) {
  if (!cc_valid_slot(p, i)) return(p)
  i  <- as.integer(i)
  cr <- cc_get(p, i)
  if (!cc_reset_ready(cr) || cc_left(st) != 0) return(p)
  pos <- cc_pick(pos, names(CC_POSITIONS), cr$cc_position %||% "Wing")
  if (!all(unlist(cc_fit(st, pos)) == unlist(st[names(CC_FLOOR)]))) return(p)
  for (k in c("shooting", "speed", "defense")) cr[[k]] <- cr[[k]] + st[[k]] - cr$base[[k]]
  cr$max_stamina <- cr$max_stamina + st$stamina - cr$base$stamina
  cr$stamina <- cr$max_stamina
  cr$base <- st[names(CC_FLOOR)]
  cr$cc_position    <- pos
  cr$cc_home        <- cc_pick(home, names(CC_HOMES), cr$cc_home %||% names(CC_HOMES)[1])
  cr$cc_celebration <- cc_pick(cel, names(CC_CELEBRATIONS), cr$cc_celebration %||% names(CC_CELEBRATIONS)[1])
  cr$cd_off <- 0; cr$cd_def <- 0   # the next reset needs two new drills
  cc_set(p, i, cr)
}

# ---- Lines the battle code shows (called through cc_hook in app.R) -------
cc_home_line <- function(p, map) {
  h <- p$cc_home
  if (is.null(h) || is.null(map) || !(map %in% (CC_HOMES[[h]] %||% character(0)))) return(character(0))
  sprintf("Home court! The %s crowd is behind %s.", h, p$name)
}
cc_celebrate_line <- function(p) {
  k <- p$cc_celebration
  if (is.null(k) || length(k) != 1 || !(k %in% names(CC_CELEBRATIONS))) return(character(0))
  sprintf(CC_CELEBRATIONS[[k]], p$name)
}

# What the create screen starts with: a fresh build, or the creature being reset
cc_init <- function(p = NULL, respec = NULL) {
  if (!is.null(respec) && cc_valid_slot(p, respec)) {
    cr <- cc_get(p, as.integer(respec))
    style <- names(CC_STYLES)[match(cr$species %||% cr$name, CC_STYLES)]
    style <- if (length(style) && !is.na(style[1])) style[1] else "Shooter"
    pos <- cc_pick(cr$cc_position, names(CC_POSITIONS), CC_STYLE_POS[[style]])
    return(list(mode = "respec", slot = as.integer(respec), name = cr$name, style = style, pos = pos,
                home = cc_pick(cr$cc_home, names(CC_HOMES), names(CC_HOMES)[1]),
                cel = cc_pick(cr$cc_celebration, names(CC_CELEBRATIONS), names(CC_CELEBRATIONS)[1]),
                stats = cc_fit(cr$base %||% CC_FLOOR, pos)))
  }
  list(mode = "new", slot = NULL, name = "", style = "Shooter", pos = CC_STYLE_POS[["Shooter"]],
       home = names(CC_HOMES)[1], cel = names(CC_CELEBRATIONS)[1],
       stats = cc_suggest("Shooter"))
}

# ---- UI ------------------------------------------------------------
cc_css <- "
.cc .cc-row { display: flex; align-items: center; justify-content: space-between; gap: 8px;
              border-top: 1px solid #2d333d; padding: 9px 0; }
.cc .cc-name { font-weight: 700; font-size: 15px; }
.cc .cc-val { color: #ffd166; font-weight: 800; font-size: 18px; min-width: 38px; text-align: right; }
.cc .cc-tip { color: #9aa4b2; font-size: 12px; }
.cc .cc-btns { display: flex; gap: 4px; flex-shrink: 0; }
.cc .cc-btns .btn { margin: 0; min-width: 42px; padding: 8px 6px; text-align: center; }
.cc .cc-pool { font-size: 16px; margin: 6px 0; }
.cc .cc-pool b { color: #ffd166; }
.cc .cc-pool.done b { color: #3fb950; }
.cc .cc-preview { color: #9aa4b2; font-size: 13px; margin-top: 8px; }
.cc .cc-hints { margin-top: 8px; padding: 8px 10px; border-left: 3px solid #ffd166; background: #1c2129;
                border-radius: 4px; font-size: 13px; }
.cc .cc-hints div + div { margin-top: 4px; }
.cc .cc-err { color: #ff6b6b; font-size: 13px; margin-top: 6px; }
.cc .radio label { font-size: 14px; }
.cc input[type=text], .cc select { font-size: 16px; }   /* 16px stops iPhone from zooming in */
@media (max-width: 700px) {
  .cc .cc-btns .btn { min-width: 40px; padding: 10px 4px; font-size: 14px; }
  .cc .cc-val { font-size: 16px; min-width: 32px; }
}
"

cc_ui <- function(id, starter = FALSE, init = cc_init()) {
  ns <- NS(id)
  respec <- identical(init$mode, "respec")
  picks <- tagList(
    radioButtons(ns("pos"), "Position",
                 choices = setNames(names(CC_POSITIONS), vapply(names(CC_POSITIONS), function(k)
                   sprintf("%s: %s", k, CC_POSITIONS[[k]]$desc), "")),
                 selected = init$pos),
    selectInput(ns("home"), "Home court (the crowd gets loud when you play there)",
                choices = names(CC_HOMES), selected = init$home, width = "100%"),
    selectInput(ns("cel"), "Signature celebration (after a win)",
                choices = names(CC_CELEBRATIONS), selected = init$cel, width = "100%"))
  div(class = "cc",
      tags$style(HTML(cc_css)),
      if (respec) {
        div(class = "card",
            div(class = "who", "Coach Center  |  Stat reset"),
            h3(paste("Reset", init$name)),
            div(class = "stats", sprintf("Play style: %s. Re-spend the %d starting points. Everything %s has earned since (levels, practice, gear) stays.",
                                         init$style, CC_POOL, init$name)),
            picks)
      } else {
        div(class = "card",
            div(class = "who", if (starter) "Coach lab  |  New creature" else "Coach Center  |  New creature"),
            h3("Create your creature"),
            div(class = "stats", if (starter) "Build your own first creature from scratch."
                                 else "Your new creature joins the bench as a Lv 1 rookie."),
            div(class = "cc-presets",
                lapply(names(CC_PRESETS), function(k) {
                  pr <- CC_PRESETS[[k]]
                  div(class = "cc-row",
                      div(div(class = "cc-name", pr$name, span(class = "cc-tip", paste0("  ", pr$by))),
                          div(class = "cc-tip", pr$desc)),
                      tags$button(class = "btn btn-quiet",
                                  onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'})", ns("preset"), k),
                                  "Load"))
                })),
            textInput(ns("name"), "Name", placeholder = sprintf("Up to %d characters", CC_NAME_MAX), width = "100%"),
            radioButtons(ns("style"), "Play style (sets the signature move)",
                         choices = setNames(names(CC_STYLES), vapply(names(CC_STYLES), function(s) {
                           sg <- sig_moves[[CC_STYLES[[s]]]]
                           sprintf("%s: %s, %s", s, sg$name, sg$desc)
                         }, "")), selected = init$style),
            picks)
      },
      div(class = "card",
          div(class = "who", "Stats"),
          div(class = "cc-tip", "No stat can start maxed out. Every stat keeps growing past these caps as you play games and practice with the coach."),
          uiOutput(ns("stats")),
          div(style = "margin-top:8px",
              actionButton(ns("suggest"), "Fit my style", class = "btn-quiet"),
              actionButton(ns("even"), "Even split", class = "btn-quiet"),
              actionButton(ns("reset"), "Clear", class = "btn-quiet"))),
      uiOutput(ns("err")),
      actionButton(ns("create"), if (respec) "Save new stats" else "Create"),
      actionButton(ns("cancel"), "Back", class = "btn-quiet"))
}

# ---- Server: the create / reset screen ----------------------------
# player:  reactive, the current save (NULL on a new game)
# starter: reactive, TRUE when this is your first creature
# opened:  reactive that changes every time the screen opens (resets it)
# done(cr): called with the finished creature (new creatures)
# cancel(): called when you back out
# respec:  reactive, the squad slot being reset (NULL when creating)
# set_player(p): saves the coach after a stat reset
cc_server <- function(id, player, starter, opened, done, cancel,
                      respec = reactive(NULL), set_player = function(p) NULL) {
  moduleServer(id, function(input, output, session) {
    init <- reactiveVal(cc_init())
    st   <- reactiveVal(cc_init()$stats)
    err  <- reactiveVal("")
    hold <- reactiveVal(NULL)   # a preset's style, so its stats aren't swapped for the style's
    is_respec <- reactive(identical(init()$mode, "respec"))
    cur_style <- reactive(if (is_respec()) init()$style else input$style %||% init()$style)
    cur_pos   <- reactive(cc_pick(input$pos, names(CC_POSITIONS), init()$pos))

    observeEvent(opened(), {
      i0 <- cc_init(isolate(player()), isolate(respec()))
      init(i0); st(i0$stats); err(""); hold(NULL)
    }, ignoreInit = TRUE)

    observeEvent(input$style, {
      keep <- identical(hold(), input$style)
      hold(NULL)
      if (keep || is_respec()) return()
      pos <- CC_STYLE_POS[[input$style]] %||% cur_pos()
      if (!identical(input$pos, pos)) updateRadioButtons(session, "pos", selected = pos)
      st(cc_suggest(input$style, pos))
    }, ignoreInit = TRUE)

    # a new position can lower a cap: pull anything over it back into the pool
    observeEvent(input$pos, st(cc_fit(st(), cur_pos())), ignoreInit = TRUE)

    observeEvent(input$preset, {
      pr <- CC_PRESETS[[as.character(input$preset)]]
      if (is.null(pr) || is_respec()) return()
      if (!identical(input$style, pr$style)) hold(pr$style)
      updateTextInput(session, "name", value = pr$name)
      updateRadioButtons(session, "style", selected = pr$style)
      updateRadioButtons(session, "pos", selected = pr$pos)
      updateSelectInput(session, "home", selected = pr$home)
      updateSelectInput(session, "cel", selected = pr$cel)
      st(pr$stats)
      err("")
    })
    observeEvent(input$suggest, st(cc_suggest(cur_style(), cur_pos())))
    observeEvent(input$even, st(cc_even(cur_pos())))
    observeEvent(input$reset, st(CC_FLOOR))

    # every +/- button sends "stat:amount" to one input
    observeEvent(input$adj, {
      a <- strsplit(as.character(input$adj), ":", fixed = TRUE)[[1]]
      if (length(a) == 2) st(cc_adjust(st(), a[1], suppressWarnings(as.numeric(a[2])), cur_pos()))
    })

    output$stats <- renderUI({
      s <- st(); ns <- session$ns
      pos <- cur_pos(); caps <- cc_caps(pos)
      left <- cc_left(s)
      rows <- lapply(names(CC_FLOOR), function(k) {
        info <- CC_STAT_INFO[[k]]
        b <- function(amt) {
          blocked <- if (amt < 0) s[[k]] <= CC_FLOOR[[k]] else (left <= 0 || s[[k]] >= caps[[k]])
          tags$button(class = paste("btn", if (amt < 0) "btn-quiet"),
                      disabled = if (blocked) NA,
                      onclick = sprintf("Shiny.setInputValue('%s', '%s:%d', {priority:'event'})", ns("adj"), k, amt),
                      if (amt < 0) as.character(amt) else paste0("+", amt))
        }
        div(class = "cc-row",
            div(div(class = "cc-name", info$label,
                    if (k == "stamina") span(class = "cc-tip", " (+2 per point)")),
                div(class = "cc-tip", sprintf("%s  |  starts %d to %d", info$tip, CC_FLOOR[[k]], caps[[k]]))),
            div(class = "cc-val", s[[k]]),
            div(class = "cc-btns", b(-5), b(-1), b(1), b(5)))
      })
      # what these stats mean in a real game, using the battle math
      probe <- list(shooting = s$shooting, speed = s$speed, defense = s$defense, stamina = s$stamina)
      dfd   <- list(defense = CC_TEST_DEF)
      pct <- function(m) round(100 * clamp(make_chance(probe, dfd, moves[[m]])))
      tagList(
        div(class = paste("cc-pool", if (left == 0) "done"),
            "Points left: ", tags$b(sprintf("%d / %d", left, CC_POOL))),
        rows,
        div(class = "cc-preview",
            sprintf("OVR %d  |  Fresh, against a %d DEF defender: Jumper %d%%, Three %d%%, Drive %d%%",
                    round(mean(c(s$shooting, s$speed, s$defense))), CC_TEST_DEF,
                    pct("Jumper"), pct("Three"), pct("Drive"))),
        div(class = "cc-hints", div(tags$b("Coach's tips")),
            lapply(cc_tips(s, cur_style(), pos), div)))
    })

    output$err <- renderUI(if (nzchar(err())) div(class = "cc", div(class = "cc-err", err())))

    observeEvent(input$create, {
      p <- player()
      s <- st()
      if (cc_left(s) > 0) { err(sprintf("You still have %d points to spend.", cc_left(s))); return() }
      if (is_respec()) {
        slot <- init()$slot
        if (!cc_valid_slot(p, slot) || !cc_reset_ready(cc_get(p, slot))) {
          err("This creature needs two coach lab drills (one offense, one defense) before a reset."); return()
        }
        p2 <- cc_apply_respec(p, slot, s, cur_pos(), input$home, input$cel)
        err("")
        set_player(p2)
        cancel()
        return()
      }
      is_starter <- isTRUE(starter())
      prob <- cc_name_problem(input$name, if (is_starter) character(0) else cc_taken_names(p))
      if (!is.null(prob)) { err(prob); return() }
      if (!is_starter && !cc_squad_has_room(p)) { err(sprintf("Your squad is full (%d).", SQUAD_MAX)); return() }
      style <- input$style %||% "Shooter"
      if (!(style %in% names(CC_STYLES))) return()
      err("")
      cr <- cc_build(input$name, style, s, cur_pos(), input$home, input$cel)
      # remember a ready-made pick that was kept as is (name and style), e.g. so
      # Frostbite gets its Super Steals from defense_specialists.R
      pk <- as.character(input$preset %||% "")
      if (pk %in% names(CC_PRESETS) && identical(trimws(input$name), CC_PRESETS[[pk]]$name) &&
          identical(style, CC_PRESETS[[pk]]$style)) cr$cc_preset <- pk
      done(cr)
    })
    observeEvent(input$cancel, { err(""); cancel() })
  })
}
