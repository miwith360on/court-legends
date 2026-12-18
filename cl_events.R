# Court Legends: optional Draft Night and skills contests.
# Store cl_events as a coach field so records follow the active creature.
cl_ev_state <- function(p) {
  s <- p$cl_events
  if (!is.list(s)) s <- list()
  if (is.null(s$draft)) s$draft <- list()
  if (is.null(s$best)) s$best <- list()
  s
}
cl_ev_draft_open <- function(p) {
  is.list(p$league) && identical(p$league$phase, "season") &&
    isTRUE(p$league$week == 1) && length(p$bench) < SQUAD_MAX - 1L
}
cl_ev_offer <- function(p, pool) {
  if (!cl_ev_draft_open(p)) return(p)
  s <- cl_ev_state(p)
  season <- p$league$season
  if (identical(s$draft$season, season)) return(p)
  pool <- sort(unique(as.character(pool)))
  if (length(pool) < 3L) return(p)
  order <- sample(pool)
  s$draft <- list(season = season, cpu = head(order, 2L),
                  options = head(order[-c(1L, 2L)], 3L), pick = NULL)
  p$cl_events <- s
  p
}
cl_ev_pick <- function(p, kind, recruit) {
  if (!cl_ev_draft_open(p)) return(p)
  s <- cl_ev_state(p)
  if (!identical(s$draft$season, p$league$season) ||
      !is.null(s$draft$pick) || !is.character(kind) || length(kind) != 1L ||
      !kind %in% s$draft$options) return(p)
  cpu <- recruit(kind)
  if (is.null(cpu)) return(p)
  p$bench <- append(p$bench, list(cpu))
  s$draft$pick <- kind
  p$cl_events <- s
  p
}
cl_ev_start <- function(p, mode) {
  if (!mode %in% c("three", "dunk")) return(p)
  s <- cl_ev_state(p)
  if (!is.null(s$contest) && s$contest$turn < 5L) return(p)
  s$contest <- list(mode = mode, turn = 0L, score = 0L, log = character())
  p$cl_events <- s
  p
}
cl_ev_attempt <- function(p, bold = FALSE, roll = runif(1L)) {
  s <- cl_ev_state(p)
  a <- s$contest
  if (is.null(a) || a$turn >= 5L) return(p)
  skill <- if (a$mode == "three") p$shooting else (p$speed + p$max_stamina / 2) / 2
  if (!is.numeric(skill) || length(skill) != 1L || !is.finite(skill)) skill <- 60
  chance <- max(.15, min(.93, .62 + (skill - 65) / 240 - if (bold) .23 else 0))
  pts <- if (roll < chance) if (bold) 3L else 2L else 0L
  a$turn <- a$turn + 1L
  a$score <- a$score + pts
  move <- if (a$mode == "three") {
    if (bold) "Money ball" else "Set shot"
  } else {
    if (bold) "360 dunk" else "Two-hand dunk"
  }
  a$log <- c(a$log, sprintf("%s: %s", move, if (pts) paste0("+", pts) else "miss"))
  if (a$turn == 5L) {
    previous <- s$best[[a$mode]]
    if (is.null(previous) || a$score > previous) {
      s$best[[a$mode]] <- a$score
      if (a$score >= 10L) {
        p$coins <- p$coins + 25L
        a$log <- c(a$log, "New high score: +25 coins.")
      }
    }
  }
  s$contest <- a
  p$cl_events <- s
  p
}
cl_ev_server <- function(input, output, rv, save_game) {
  change <- function(f) {
    if (!identical(rv$stage, "hub") || is.null(rv$player)) return()
    p <- f(rv$player)
    if (!identical(p, rv$player)) {
      rv$player <- p
      save_game(p)
    }
  }
  output$cl_events_card <- renderUI({
    p <- rv$player
    if (is.null(p)) return(NULL)
    s <- cl_ev_state(p)
    a <- s$contest
    in_progress <- !is.null(a) && a$turn < 5L
    draft <- s$draft
    current <- !is.null(p$league) && identical(draft$season, p$league$season)
    active <- cl_ev_draft_open(p)
    try_again <- function(mode) s$best[[mode]] %||% "—"
    tags$details(class = "card",
      tags$summary(class = "who", "Coach Center | Draft and contests"),
      tags$p(class = "stats", "Draft Night • One prospect in Week 1 of each league season. Leave a bench spot open."),
      if (current) tags$p(class = "stats", paste("CPU picks:", paste(draft$cpu, collapse = ", "))),
      if (current && !is.null(draft$pick)) tags$p(class = "stats", paste("Your pick:", draft$pick)),
      if (active && !current) actionButton("cl_ev_open", "Open Draft Night", class = "btn-sig"),
      if (active && current && is.null(draft$pick))
        tagList(selectInput("cl_ev_kind", "Remaining prospects", choices = draft$options),
                actionButton("cl_ev_pick", "Draft prospect", class = "btn-sig")),
      tags$p(class = "stats", sprintf("Skills contests • High scores: Three-point %s | Dunk %s",
                                      try_again("three"), try_again("dunk"))),
      if (!in_progress)
        tagList(actionButton("cl_ev_three", "Three-point contest"), actionButton("cl_ev_dunk", "Dunk contest")),
      if (!is.null(a))
        tags$p(class = "stats", sprintf("%s • %d/5 attempts • %d points",
          if (a$mode == "three") "Three-point contest" else "Dunk contest", a$turn, a$score)),
      if (in_progress)
        tagList(actionButton("cl_ev_safe", if (a$mode == "three") "Set shot (2)" else "Two-hand dunk (2)"),
                actionButton("cl_ev_bold", if (a$mode == "three") "Money ball (3)" else "360 dunk (3)")),
      if (!is.null(a) && length(a$log)) tags$ul(lapply(a$log, tags$li))
    )
  })
  observeEvent(input$cl_ev_open, change(function(p) cl_ev_offer(p, setdiff(names(species), STARTERS))), ignoreInit = TRUE)
  observeEvent(input$cl_ev_pick, change(function(p) {
    cl_ev_pick(p, input$cl_ev_kind, function(kind) {
      if (!kind %in% names(species)) return(NULL)
      to_recruit(make_cpu(max(1L, as.integer(p$level) - 2L), kind))
    })
  }), ignoreInit = TRUE)
  observeEvent(input$cl_ev_three, change(function(p) cl_ev_start(p, "three")), ignoreInit = TRUE)
  observeEvent(input$cl_ev_dunk, change(function(p) cl_ev_start(p, "dunk")), ignoreInit = TRUE)
  observeEvent(input$cl_ev_safe, change(function(p) cl_ev_attempt(p)), ignoreInit = TRUE)
  observeEvent(input$cl_ev_bold, change(function(p) cl_ev_attempt(p, TRUE)), ignoreInit = TRUE)
}
