# ============================================================
# Court Legends  -  Draft night (its own module)
#
# Before Week 1 of every league season, the League Office holds a draft.
# Eight wild creatures sign up, and the six teams take turns picking one each.
# You pick too, so your squad isn't just random catches from the tall grass.
#
#   The pool:     8 wild creatures around your level (built with make_cpu(),
#                 like every wild creature, so they can already be evolved).
#   The order:    shuffled each season. Teams ahead of you pick first; when it's
#                 your turn you pick one or pass, then the rest pick.
#   Your pick:    joins your bench, like a recruit. With a full squad you can
#                 only pass (make room at a Coach Center first).
#   Their picks:  each CPU team takes the best creature left for its style
#                 (shooters want shooters, fast teams want speed, everyone else
#                 the highest OVR). In league games that team sends out its
#                 rookie about 1 game in 3, at the team's usual level.
#   Skipping:     play Week 1 before you pick and you pass; the teams still draft.
#
# Same limits as you: CPU teams draft from the same pool, by the same stats you
# see, one pick each. No stat changes.
#
# How it plugs in: this file wraps lg_screen_ui() and lg_cpu() from league.R,
# and dn_server() handles the picks. Take this file away and the league plays
# like before (drafted creatures already on your bench stay).
# ============================================================

DN_POOL   <- 8
DN_ROOKIE <- 1 / 3   # how often a CPU team sends out its rookie

dn_kinds <- function() setdiff(names(species), get0("CL_SECRET_KINDS", ifnotfound = character(0)))

# Signed-up creatures for this season
dn_make_pool <- function(p) {
  lapply(seq_len(DN_POOL), function(i) {
    cr <- to_recruit(make_cpu(max(1, (p$level %||% 1) + sample(-1:1, 1)), kind = sample(dn_kinds(), 1)))
    cr$dn_from <- "Draft night"
    cr
  })
}

dn_new <- function(p) {
  lg <- p$league
  list(season = lg$season, pool = dn_make_pool(p), order = sample(c(LG_YOU, names(LG_TEAMS))),
       picks = list(), turn = 1, done = FALSE)
}

# The draft for the current season, if there is one to show
dn_get <- function(p) {
  d <- p$league$draft
  if (is.list(d) && identical(as.numeric(d$season), as.numeric(p$league$season))) d else NULL
}

# A draft can start before Week 1 of a season, when nothing's been played yet
dn_can_start <- function(p) {
  lg <- p$league
  !is.null(lg) && identical(lg$phase, "season") && identical(as.numeric(lg$week), 1) && !length(lg$res) && is.null(dn_get(p))
}

dn_taken <- function(d) unlist(d$picks)
dn_left  <- function(d) setdiff(seq_along(d$pool), dn_taken(d))

# How much a CPU team wants this creature
dn_score <- function(cr, id) {
  st <- LG_TEAMS[[id]]$style
  bonus <- if (identical(st, "shooter")) cr$shooting / 10
           else if (identical(st, "speed")) cr$speed / 10
           else 0
  ovr(cr) + bonus
}

# CPU teams pick until it's your turn (or the draft is over)
dn_run_cpu <- function(d) {
  while (d$turn <= length(d$order) && !identical(d$order[[d$turn]], LG_YOU)) {
    id <- d$order[[d$turn]]
    left <- dn_left(d)
    if (length(left)) {
      sc <- vapply(left, function(i) dn_score(d$pool[[i]], id), 0)
      d$picks[[id]] <- left[[which.max(sc)]]
    }
    d$turn <- d$turn + 1
  }
  if (d$turn > length(d$order)) d$done <- TRUE
  d
}

# Your pick (i = pool slot) or pass (i = 0)
dn_you_pick <- function(p, i) {
  d <- dn_get(p)
  if (is.null(d) || d$done || !identical(d$order[[d$turn]], LG_YOU)) return(list(p = p, line = NULL))
  line <- "You passed on your pick."
  if (i > 0 && i %in% dn_left(d) && length(p$bench %||% list()) + 1 < SQUAD_MAX) {
    cr <- d$pool[[i]]
    p$bench <- c(p$bench %||% list(), list(cr))
    d$picks[[LG_YOU]] <- i
    line <- sprintf("You drafted %s (Lv %d). It's on your bench now.", cr$name, cr$level)
  }
  d$turn <- d$turn + 1
  d <- dn_run_cpu(d)
  p$league$draft <- d
  list(p = p, line = line)
}

# ---- What it looks like in the League Office ----------------------------------
dn_who <- function(id) if (identical(id, LG_YOU)) "You" else LG_TEAMS[[id]]$name

dn_cr_line <- function(cr) {
  sprintf("%s  Lv %d  |  OVR %d  |  SHT %d | SPD %d | DEF %d | STA %d",
          cr$name, cr$level, ovr(cr), cr$shooting, cr$speed, cr$defense, cr$max_stamina)
}

dn_card <- function(p) {
  d <- dn_get(p)
  if (is.null(d)) {
    if (!dn_can_start(p)) return(NULL)
    return(div(class = "card", style = "border-color:#ffd166",
      div(class = "who", style = "color:#ffd166", "Draft night"),
      h3(sprintf("Season %d draft", p$league$season)),
      div(class = "stats", sprintf("%d wild creatures signed up. The six teams take turns picking one each, and you pick too.", DN_POOL)),
      tags$button(class = "btn btn-sig", "Open the draft",
                  onclick = "Shiny.setInputValue('dn_open', Math.random(), {priority:'event'})")))
  }
  if (isTRUE(d$done) && (p$league$week > 1 || length(p$league$res))) return(NULL)   # shown until Week 1 is played
  my_turn <- !d$done && identical(d$order[[d$turn]], LG_YOU)
  full <- length(p$bench %||% list()) + 1 >= SQUAD_MAX
  picks <- lapply(seq_along(d$order), function(k) {
    id <- d$order[[k]]; i <- d$picks[[id]]
    txt <- if (!is.null(i)) d$pool[[i]]$name else if (k < d$turn) "passed" else if (k == d$turn && my_turn) "on the clock" else "..."
    div(class = "stats", sprintf("%d. %s: %s", k, dn_who(id), txt))
  })
  left <- dn_left(d)
  div(class = "card", style = "border-color:#ffd166",
      div(class = "who", style = "color:#ffd166", sprintf("Draft night  |  Season %d", d$season)),
      h3(if (d$done) "The draft is done" else if (my_turn) "You're on the clock" else "Drafting..."),
      div(class = "summary", picks),
      if (my_turn) tagList(
        if (full) div(class = "stats", sprintf("Your squad is full (%d). Make room at a Coach Center to draft, or pass.", SQUAD_MAX)),
        lapply(left, function(i) div(class = "shop-item",
          div(div(class = "name", d$pool[[i]]$name), div(class = "desc", dn_cr_line(d$pool[[i]]))),
          if (!full) tags$button(class = "btn", "Draft",
                                 onclick = sprintf("Shiny.setInputValue('dn_pick', %d, {priority:'event'})", i)))),
        tags$button(class = "btn btn-quiet", "Pass",
                    onclick = "Shiny.setInputValue('dn_pick', 0, {priority:'event'})")),
      if (d$done) div(class = "stats", "CPU teams send out their rookie about 1 game in 3 this season."))
}

# ---- Wraps (each only once) -------------------------------------------------------
if (exists("lg_screen_ui", mode = "function") && !isTRUE(attr(lg_screen_ui, "dn_wrapped"))) {
  dn_base_screen <- lg_screen_ui
  lg_screen_ui <- function(p, msg = character(0)) {
    ui <- dn_base_screen(p, msg)
    card <- tryCatch(dn_card(p), error = function(e) NULL)
    if (is.null(card)) return(ui)
    # right under the season header
    if (length(ui) >= 2) tagList(ui[[1]], ui[[2]], card, ui[-(1:2)]) else tagList(card, ui)
  }
  attr(lg_screen_ui, "dn_wrapped") <- TRUE
}

# A CPU team sends out its draft pick about 1 game in 3
if (exists("lg_cpu", mode = "function") && !isTRUE(attr(lg_cpu, "dn_wrapped"))) {
  dn_base_lg_cpu <- lg_cpu
  lg_cpu <- function(p, id, kind = "season") {
    cpu <- dn_base_lg_cpu(p, id, kind)
    tryCatch({
      d <- dn_get(p)
      i <- if (!is.null(d)) d$picks[[id]] else NULL
      if (is.null(i) || runif(1) >= DN_ROOKIE) return(cpu)
      t <- lg_team(id)
      rk <- make_cpu(lg_level(p, id, kind), kind = kind_of(d$pool[[i]]), style = t$style)
      rk$persona <- t$persona
      rk <- ds_call("ds_cpu_setup", rk, rk, NULL)
      lo_call("lo_cpu", rk, rk)
    }, error = function(e) cpu)
  }
  attr(lg_cpu, "dn_wrapped") <- TRUE
}

# ---- Server side ----------------------------------------------------------------
dn_server <- function(input, output, rv) {
  observeEvent(input$dn_open, {
    p <- rv$player
    if (is.null(p) || !dn_can_start(p)) return()
    p$league$draft <- dn_run_cpu(dn_new(p))
    rv$player <- p
    save_game(p)
  })

  observeEvent(input$dn_pick, {
    p <- rv$player
    i <- suppressWarnings(as.integer(input$dn_pick))
    if (is.null(p) || length(i) != 1 || is.na(i)) return()
    out <- dn_you_pick(p, i)
    if (is.null(out$line)) return()
    rv$player <- out$p
    rv$lg_msg <- out$line
    save_game(out$p)
  })

  # Playing Week 1 before your pick counts as a pass (runs before the league's own handler)
  observeEvent(input$lg_play, {
    p <- rv$player
    d <- if (!is.null(p)) dn_get(p) else NULL
    if (is.null(d) || d$done) return()
    rv$player <- dn_you_pick(p, 0)$p
  }, priority = 10)
}
