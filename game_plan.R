# ============================================================
# Court Legends  -  Game plan before tip-off (its own module)
#
# Pick a plan in the Coach Center. It sticks for every game until you change
# it, so you can switch before any tip-off.
#
#   Push the pace    quick shots: jumpers and drives.        Fits fast creatures.
#   Pound the paint  drives, slams and offensive rebounds.   Fits big defenders.
#   Bomb threes      every shot worth 3 or more.              Fits shooters.
#   No plan          everything plays like before.
#
# How a plan fits your creature, by its own stats:
#   the plan's stat is its BEST stat     -> plan shots +5%
#   the plan's stat is in the middle     -> plan shots +2%
#   the plan's stat is its WORST stat    -> plan shots -3% (it fights the plan)
#   every shot outside the plan          -> -2% (you're focused elsewhere)
# Pound the paint also moves offensive rebound odds by the same fit amount.
#
# Same rule for everyone: CPU creatures pick a plan too (the one that fits
# their best stat) and you see their plan at tip-off, so you can read the
# matchup. Their shot picking sees the same numbers you do. No stat changes,
# no stacking: one flat edge per shot.
#
# How it plugs in: this file wraps make_chance(), oreb_chance(), make_cpu(),
# persona_line() and hub_card() from app.R, and gp_server() draws the plan
# picker in the Coach Center. Take this file away and nobody has a plan.
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "gp_plan"))

GP_PLANS <- list(
  pace  = list(name = "Push the pace",   stat = "speed",    shots = c("jumper", "inside"),
               desc = "Quick shots: jumpers and drives"),
  paint = list(name = "Pound the paint", stat = "defense",  shots = c("inside"), boards = TRUE,
               desc = "Drives, slams and offensive rebounds"),
  three = list(name = "Bomb threes",     stat = "shooting", shots = c("three"),
               desc = "Every shot worth 3 or more")
)
GP_BEST <- 0.05; GP_MID <- 0.02; GP_WORST <- -0.03; GP_OFF <- -0.02

gp_plan_of <- function(cr) {
  k <- cr$gp_plan
  if (is.character(k) && length(k) == 1 && k %in% names(GP_PLANS)) k else NULL
}

# A shot is a three (3+ points), a jumper (a 2 off shooting) or inside (anything else)
gp_shot_kind <- function(move) {
  if ((move$pts %||% 0) >= 3) "three" else if (identical(move$stat, "shooting")) "jumper" else "inside"
}

# How well a plan fits a creature: +5%, +2% or -3%
gp_fit <- function(cr, k) {
  st <- GP_PLANS[[k]]$stat
  s <- c(shooting = cr$shooting %||% 0, speed = cr$speed %||% 0, defense = cr$defense %||% 0)
  if (s[[st]] >= max(s)) GP_BEST else if (s[[st]] <= min(s)) GP_WORST else GP_MID
}

gp_shot_mod <- function(cr, move) {
  k <- gp_plan_of(cr)
  if (is.null(k) || is.null(move$stat) || is.na(move$stat)) return(0)
  if (gp_shot_kind(move) %in% GP_PLANS[[k]]$shots) gp_fit(cr, k) else GP_OFF
}

gp_fit_word <- function(f) if (f >= GP_BEST) "great fit" else if (f > 0) "okay fit" else "bad fit"

# The plan that fits a creature best (how CPUs pick)
gp_best_plan <- function(cr) {
  f <- vapply(names(GP_PLANS), function(k) gp_fit(cr, k), 0)
  names(f)[which.max(f)]
}

gp_line <- function(cr) {
  k <- gp_plan_of(cr)
  if (is.null(k)) return(NULL)
  f <- gp_fit(cr, k)
  sprintf("%s's game plan: %s (%s, %+.0f%% on plan shots).", cr$name, GP_PLANS[[k]]$name, gp_fit_word(f), f * 100)
}

# ---- Wraps (each only once) ------------------------------------------------
if (!isTRUE(attr(make_chance, "gp_wrapped"))) {
  gp_base_chance <- make_chance
  make_chance <- function(attacker, defender, move) {
    gp_base_chance(attacker, defender, move) + tryCatch(gp_shot_mod(attacker, move), error = function(e) 0)
  }
  attr(make_chance, "gp_wrapped") <- TRUE
}

if (!isTRUE(attr(oreb_chance, "gp_wrapped"))) {
  gp_base_oreb <- oreb_chance
  oreb_chance <- function(att, def) {
    base <- gp_base_oreb(att, def)
    k <- gp_plan_of(att)
    if (is.null(k) || !isTRUE(GP_PLANS[[k]]$boards)) return(base)
    max(0.02, min(0.95, base + tryCatch(gp_fit(att, k), error = function(e) 0)))
  }
  attr(oreb_chance, "gp_wrapped") <- TRUE
}

# CPUs pick the plan that fits their best stat
if (!isTRUE(attr(make_cpu, "gp_wrapped"))) {
  gp_base_make_cpu <- make_cpu
  make_cpu <- function(...) {
    cpu <- gp_base_make_cpu(...)
    tryCatch({ cpu$gp_plan <- gp_best_plan(cpu); cpu }, error = function(e) cpu)
  }
  attr(make_cpu, "gp_wrapped") <- TRUE
}

# At tip-off: their plan
if (!isTRUE(attr(persona_line, "gp_wrapped"))) {
  gp_base_persona <- persona_line
  persona_line <- function(cr) {
    out <- gp_base_persona(cr)
    l <- tryCatch(gp_line(cr), error = function(e) NULL)
    c(out, l)
  }
  attr(persona_line, "gp_wrapped") <- TRUE
}

# Your plan on your Coach Center card
if (!isTRUE(attr(hub_card, "gp_wrapped"))) {
  gp_base_hub_card <- hub_card
  hub_card <- function(p) {
    card <- gp_base_hub_card(p)
    l <- tryCatch(gp_line(p), error = function(e) NULL)
    if (is.null(l)) return(card)
    tagAppendChild(card, div(class = "stats", l))
  }
  attr(hub_card, "gp_wrapped") <- TRUE
}

# ---- The plan picker in the Coach Center ----------------------------------
gp_server <- function(input, output, rv) {
  output$gp_card <- renderUI({
    p <- rv$player
    req(p)
    cur <- gp_plan_of(p)
    div(class = "card", style = "border-color:#3fb950",
        div(class = "who", style = "color:#3fb950",
            sprintf("Game plan  |  %s", if (is.null(cur)) "No plan" else GP_PLANS[[cur]]$name)),
        lapply(names(GP_PLANS), function(k) {
          f <- gp_fit(p, k)
          div(class = "shop-item",
              div(div(class = "name", GP_PLANS[[k]]$name),
                  div(class = "desc", sprintf("%s. For %s: %s (%+.0f%%). Other shots -2%%.",
                                              GP_PLANS[[k]]$desc, p$name, gp_fit_word(f), f * 100))),
              if (identical(cur, k)) tags$span(class = "desc", "Current plan")
              else tags$button(class = "btn btn-quiet", "Use plan",
                               onclick = sprintf("Shiny.setInputValue('gp_pick', '%s', {priority:'event'})", k)))
        }),
        if (!is.null(cur)) tags$button(class = "btn btn-quiet", "No plan",
                                       onclick = "Shiny.setInputValue('gp_pick', 'none', {priority:'event'})"),
        div(class = "stats", "Your plan sticks for every game until you change it. CPUs pick one too, by the same rules."))
  })

  observeEvent(input$gp_pick, {
    p <- rv$player
    k <- input$gp_pick
    if (is.null(p) || !is.character(k) || length(k) != 1) return()
    if (identical(k, "none")) p$gp_plan <- NULL
    else if (k %in% names(GP_PLANS)) p$gp_plan <- k
    else return()
    rv$player <- p
    save_game(p)
  })
}
