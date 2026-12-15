# ============================================================
# Court Legends  -  Character creation (its own module)
#
# Make your own creature (or load a ready-made one): give it a name, pick a play style (which sets
# its signature move), and spend a pool of stat points. No looks, just stats.
#
# Two ways in:
#   - Coach lab, new game: "Create your own" instead of a starter
#   - Coach Center: "Create a creature" adds a Lv 1 rookie to your bench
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

# Every stat starts at the floor. Each point is +1 shooting, speed or
# defense, or +2 max stamina. 60 points lands a creature right in line
# with the starters (they're worth 50 to 70 points on the same scale).
CC_FLOOR   <- list(shooting = 50, speed = 50, defense = 50, stamina = 90)
CC_CAP     <- list(shooting = 90, speed = 90, defense = 90, stamina = 140)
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

# Ready-made creatures you can load on the create screen, then tweak or keep.
# Each one spends exactly the 60-point pool, inside the normal caps.
CC_PRESETS <- list(
  northern_static = list(
    name = "Northern Static", style = "Slasher", by = "Claude's pick",
    desc = "A crafty playmaker: quick hands, sneaky steals, and an Ankle Breaker crossover.",
    # speed drives the steal math (and makes them hard to strip), so it gets most of the points
    stats = list(shooting = 62, speed = 90, defense = 58, stamina = 90)),
  frostbite = list(
    name = "Frostbite", style = "Big defender", by = "Claude's pick",
    desc = "A lockdown defender who freezes scorers. Maxed defense, quick enough to jump passing lanes.",
    # defense for every shot against him and rebounds, speed for steals
    stats = list(shooting = 52, speed = 68, defense = 90, stamina = 90))
)

cc_spent <- function(st) {
  sum(vapply(names(CC_FLOOR), function(k) (st[[k]] - CC_FLOOR[[k]]) / CC_STEP[[k]], numeric(1)))
}
cc_left <- function(st) CC_POOL - cc_spent(st)

# Change one stat by n points, staying inside the floor, the cap and the pool
cc_adjust <- function(st, key, n) {
  if (!(key %in% names(CC_FLOOR)) || !is.numeric(n) || is.na(n)) return(st)
  if (n > 0) n <- min(n, cc_left(st), (CC_CAP[[key]] - st[[key]]) / CC_STEP[[key]])
  if (n < 0) n <- max(n, -(st[[key]] - CC_FLOOR[[key]]) / CC_STEP[[key]])
  st[[key]] <- st[[key]] + n * CC_STEP[[key]]
  st
}

# Spread the pool evenly: 15 points in each stat
cc_even <- function() {
  st <- CC_FLOOR
  for (k in names(st)) st <- cc_adjust(st, k, CC_POOL / length(CC_FLOOR))
  st
}

# A starting spread that fits the style, so the screen opens on something playable:
# the species' own stats, then trimmed or topped up to spend exactly the pool
cc_spent_on <- function(st, k) (st[[k]] - CC_FLOOR[[k]]) / CC_STEP[[k]]
cc_suggest <- function(style) {
  sp <- species[[CC_STYLES[[style %||% "Shooter"]] %||% "Blazehoop"]]
  st <- CC_FLOOR
  for (k in names(st)) {
    v <- max(CC_FLOOR[[k]], min(CC_CAP[[k]], sp[[k]]))
    st[[k]] <- CC_FLOOR[[k]] + CC_STEP[[k]] * round((v - CC_FLOOR[[k]]) / CC_STEP[[k]])
  }
  while (cc_left(st) < 0) {        # too much: take from the stat it cares about least
    ks <- Filter(function(k) cc_spent_on(st, k) > 0, names(st))
    k  <- ks[which.min(vapply(ks, function(k) cc_spent_on(st, k), numeric(1)))]
    st <- cc_adjust(st, k, -1)
  }
  while (cc_left(st) > 0) {        # points left: put them into its best stat
    ks <- Filter(function(k) st[[k]] < CC_CAP[[k]], names(st))
    if (!length(ks)) break
    k  <- ks[which.max(vapply(ks, function(k) cc_spent_on(st, k), numeric(1)))]
    st <- cc_adjust(st, k, 1)
  }
  st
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

# Build the creature. Same shape as new_creature(), plus species, base and custom.
cc_build <- function(nm, style, st) {
  sp <- CC_STYLES[[style]]
  cr <- new_creature(sp)
  cr$name    <- trimws(nm)
  cr$species <- sp
  cr$custom  <- TRUE
  cr$shooting <- st$shooting; cr$speed <- st$speed; cr$defense <- st$defense
  cr$max_stamina <- st$stamina; cr$stamina <- st$stamina
  cr$base <- list(shooting = st$shooting, speed = st$speed, defense = st$defense, stamina = st$stamina)
  cr
}

# Put a new creature on the coach's bench (it plays as a Lv 1 rookie)
cc_add_to_squad <- function(p, cr) {
  for (f in COACH_FIELDS) cr[[f]] <- NULL
  p$bench[[length(p$bench %||% list()) + 1]] <- cr
  p
}
cc_squad_has_room <- function(p) !is.null(p) && length(p$bench %||% list()) + 1 < SQUAD_MAX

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
.cc .cc-err { color: #ff6b6b; font-size: 13px; margin-top: 6px; }
.cc .radio label { font-size: 14px; }
.cc input[type=text] { font-size: 16px; }   /* 16px stops iPhone from zooming in */
@media (max-width: 700px) {
  .cc .cc-btns .btn { min-width: 40px; padding: 10px 4px; font-size: 14px; }
  .cc .cc-val { font-size: 16px; min-width: 32px; }
}
"

cc_ui <- function(id, starter = FALSE) {
  ns <- NS(id)
  div(class = "cc",
      tags$style(HTML(cc_css)),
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
                       }, "")))),
      div(class = "card",
          div(class = "who", "Stats"),
          uiOutput(ns("stats")),
          div(style = "margin-top:8px",
              actionButton(ns("suggest"), "Fit my style", class = "btn-quiet"),
              actionButton(ns("even"), "Even split", class = "btn-quiet"),
              actionButton(ns("reset"), "Clear", class = "btn-quiet"))),
      uiOutput(ns("err")),
      actionButton(ns("create"), "Create"),
      actionButton(ns("cancel"), "Back", class = "btn-quiet"))
}

# ---- Server -------------------------------------------------------
# player:  reactive, the current save (NULL on a new game)
# starter: reactive, TRUE when this is your first creature
# opened:  reactive that changes every time the screen opens (resets it)
# done(cr): called with the finished creature
# cancel(): called when you back out
cc_server <- function(id, player, starter, opened, done, cancel) {
  moduleServer(id, function(input, output, session) {
    st  <- reactiveVal(cc_suggest("Shooter"))
    err <- reactiveVal("")
    hold <- reactiveVal(NULL)   # a preset's style, so its stats aren't swapped for the style's

    observeEvent(opened(), { st(cc_suggest("Shooter")); err(""); hold(NULL) }, ignoreInit = TRUE)
    observeEvent(input$style, {
      keep <- identical(hold(), input$style)
      hold(NULL)
      if (!keep) st(cc_suggest(input$style))
    }, ignoreInit = TRUE)

    observeEvent(input$preset, {
      pr <- CC_PRESETS[[as.character(input$preset)]]
      if (is.null(pr)) return()
      if (!identical(input$style, pr$style)) hold(pr$style)
      updateTextInput(session, "name", value = pr$name)
      updateRadioButtons(session, "style", selected = pr$style)
      st(pr$stats)
      err("")
    })
    observeEvent(input$suggest, st(cc_suggest(input$style %||% "Shooter")))
    observeEvent(input$even, st(cc_even()))
    observeEvent(input$reset, st(CC_FLOOR))

    # every +/- button sends "stat:amount" to one input
    observeEvent(input$adj, {
      a <- strsplit(as.character(input$adj), ":", fixed = TRUE)[[1]]
      if (length(a) == 2) st(cc_adjust(st(), a[1], suppressWarnings(as.numeric(a[2]))))
    })

    output$stats <- renderUI({
      s <- st(); ns <- session$ns
      left <- cc_left(s)
      rows <- lapply(names(CC_FLOOR), function(k) {
        info <- CC_STAT_INFO[[k]]
        b <- function(amt) {
          blocked <- if (amt < 0) s[[k]] <= CC_FLOOR[[k]] else (left <= 0 || s[[k]] >= CC_CAP[[k]])
          tags$button(class = paste("btn", if (amt < 0) "btn-quiet"),
                      disabled = if (blocked) NA,
                      onclick = sprintf("Shiny.setInputValue('%s', '%s:%d', {priority:'event'})", ns("adj"), k, amt),
                      if (amt < 0) as.character(amt) else paste0("+", amt))
        }
        div(class = "cc-row",
            div(div(class = "cc-name", info$label,
                    if (k == "stamina") span(class = "cc-tip", " (+2 per point)")),
                div(class = "cc-tip", sprintf("%s  |  %d to %d", info$tip, CC_FLOOR[[k]], CC_CAP[[k]]))),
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
                    pct("Jumper"), pct("Three"), pct("Drive"))))
    })

    output$err <- renderUI(if (nzchar(err())) div(class = "cc", div(class = "cc-err", err())))

    observeEvent(input$create, {
      p <- player()
      is_starter <- isTRUE(starter())
      prob <- cc_name_problem(input$name, if (is_starter) character(0) else cc_taken_names(p))
      if (!is.null(prob)) { err(prob); return() }
      if (cc_left(st()) > 0) { err(sprintf("You still have %d points to spend.", cc_left(st()))); return() }
      if (!is_starter && !cc_squad_has_room(p)) { err(sprintf("Your squad is full (%d).", SQUAD_MAX)); return() }
      style <- input$style %||% "Shooter"
      if (!(style %in% names(CC_STYLES))) return()
      err("")
      done(cc_build(input$name, style, st()))
    })
    observeEvent(input$cancel, { err(""); cancel() })
  })
}
