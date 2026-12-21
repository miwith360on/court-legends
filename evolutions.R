# ============================================================
# Court Legends  -  Evolutions (its own module)
#
# At Lv 10 and Lv 25 a creature can evolve: a new name, a new look and a
# stat jump. Blazehoop becomes Infernodunk at 10 and Novablaze at 25.
#
#   - You choose. After a game, a creature that's ready asks to evolve:
#     "Evolve" or "Not yet". Say not yet and it asks again at its next level,
#     and the Coach Center always has an Evolve button for it.
#   - The AI plays by the same rule: any CPU creature at Lv 10 or 25 has
#     already evolved, with the same stat jump. No more, no less.
#   - Created creatures keep the name you gave them. They still get the
#     stat jump, the stars and the new look.
#   - The species stays in $species, so signature moves, loadouts, sprites
#     and save checks keep working through kind_of() in app.R.
#
# The look: in the Game Boy look the sprite changes (a darker body and a
# bolder outline at stage 1, a dark "final form" with a glow at stage 2).
# In the classic look the name gets stars and the card gets a colored edge.
#
# If this file is missing or breaks, nobody evolves and the game runs as before.
# ============================================================

EVO_LEVELS <- c(10, 25)

# Each species' two evolved forms, in order
EVO_FORMS <- list(
  Blazehoop  = c("Infernodunk", "Novablaze"),
  Dunkadon   = c("Slamodon",    "Titanodon"),
  Swishtail  = c("Swiftclaw",   "Phantomtail"),
  Rimrattler = c("Rimviper",    "Kingrattle"),
  Glasshog   = c("Boardboar",   "Tuskquake"),
  Zoomander  = c("Blurmander",  "Warpmander")
)

# What each species leans on. Its lean stat gets the extra jump.
# Rimrattler is the all-rounder, so it spreads the extra over everything.
EVO_LEAN <- list(Blazehoop = "shooting", Dunkadon = "defense", Swishtail = "speed",
                 Rimrattler = "all", Glasshog = "defense", Zoomander = "speed")

# The jump at each stage: every stat, plus the lean stat, plus max stamina
EVO_JUMP <- list(
  list(all = 4, lean = 4, stamina = 10),   # Lv 10
  list(all = 6, lean = 6, stamina = 15)    # Lv 25
)

EVO_STATS <- c("shooting", "speed", "defense")

# ---- Rules -------------------------------------------------------
evo_stage <- function(cr) {
  s <- suppressWarnings(as.integer(cr[["evo"]] %||% 0))
  if (length(s) != 1 || is.na(s)) 0L else max(0L, min(length(EVO_LEVELS), s))
}
evo_kind <- function(cr) {
  k <- kind_of(cr)
  if (length(k) == 1 && !is.na(k) && k %in% names(EVO_FORMS)) k else NULL
}
# The level for the next evolution, or NA when it's fully evolved
evo_next_level <- function(cr) {
  s <- evo_stage(cr)
  if (is.null(evo_kind(cr)) || s >= length(EVO_LEVELS)) NA else EVO_LEVELS[s + 1]
}
evo_ready <- function(cr) {
  lv <- evo_next_level(cr)
  !is.na(lv) && is.numeric(cr$level) && cr$level >= lv
}
# Ready, and you haven't said "not yet" at this level
evo_asks <- function(cr) evo_ready(cr) && !identical(as.numeric(cr$evo_hold %||% -1), as.numeric(cr$level))

evo_form_name <- function(kind, stage) {
  if (stage < 1) return(kind)
  EVO_FORMS[[kind]][stage] %||% kind
}
# A species name or an evolved form's name, back to the species
evo_base_of <- function(name) {
  if (length(name) != 1 || is.na(name)) return(NULL)
  if (name %in% names(EVO_FORMS)) return(name)
  for (k in names(EVO_FORMS)) if (name %in% EVO_FORMS[[k]]) return(k)
  NULL
}

evo_gains <- function(kind, stage) {
  j <- EVO_JUMP[[stage]]
  lean <- EVO_LEAN[[kind]] %||% "all"
  g <- setNames(as.list(rep(j$all, 3)), EVO_STATS)
  if (identical(lean, "all")) {
    for (s in EVO_STATS) g[[s]] <- g[[s]] + ceiling(j$lean / 2)
  } else if (lean %in% EVO_STATS) {
    g[[lean]] <- g[[lean]] + j$lean
  }
  g$max_stamina <- j$stamina
  g
}

# Evolve one stage. Returns list(cr, from, lines). Same for you and the CPU.
evo_apply <- function(cr) {
  if (!evo_ready(cr)) return(list(cr = cr, from = cr, lines = character(0)))
  from  <- cr
  kind  <- evo_kind(cr)
  stage <- evo_stage(cr) + 1L
  own_name <- isTRUE(cr$custom) && !(cr$name %in% c(kind, EVO_FORMS[[kind]]))
  cr$species <- kind
  cr$evo <- stage
  cr$evo_hold <- NULL
  if (!own_name) cr$name <- evo_form_name(kind, stage)
  g <- evo_gains(kind, stage)
  for (s in names(g)) cr[[s]] <- (cr[[s]] %||% 0) + g[[s]]
  cr$stamina <- cr$max_stamina
  lines <- c(
    if (own_name) sprintf("%s reached its %s form!", cr$name, if (stage == 1) "evolved" else "final")
    else sprintf("%s evolved into %s!", from$name, cr$name),
    sprintf("Shooting +%d, speed +%d, defense +%d, max stamina +%d",
            g$shooting, g$speed, g$defense, g$max_stamina))
  list(cr = cr, from = from, lines = lines)
}

# CPU creatures: evolve to match their level, no questions asked
evo_cpu <- function(cpu) {
  n <- 0
  while (evo_ready(cpu) && n < length(EVO_LEVELS)) { cpu <- evo_apply(cpu)$cr; n <- n + 1 }
  cpu
}

# Squad slots (0 = active, 1.. = bench) whose creature is ready.
# asking = TRUE leaves out the ones you told "not yet" at this level.
evo_slots <- function(p, asking = FALSE) {
  if (is.null(p)) return(integer(0))
  crs <- c(list(p), p$bench %||% list())
  ok <- vapply(crs, function(cr) is.list(cr) && (if (asking) evo_asks(cr) else evo_ready(cr)), logical(1))
  which(ok) - 1L
}
evo_get <- function(p, i) if (i == 0) p else p$bench[[i]]
# Put an evolved creature back. The active one keeps the coach's stuff.
evo_set <- function(p, i, cr) {
  if (i == 0) { for (f in COACH_FIELDS) cr[[f]] <- p[[f]]; cr$bench <- p$bench; return(cr) }
  p$bench[[i]] <- cr
  p
}
evo_valid_slot <- function(p, i) {
  i <- suppressWarnings(as.integer(i))
  !is.null(p) && length(i) == 1 && !is.na(i) && i >= 0 && i <= length(p$bench %||% list())
}

# ---- The look ------------------------------------------------------
# Stars after a name: one per stage
evo_stars <- function(cr) strrep("\u2605", evo_stage(cr))
evo_badge <- function(cr) {
  s <- evo_stage(cr)
  if (s < 1) return(NULL)
  span(class = paste("evo-stars", paste0("evo-s", s)), title = sprintf("Evolved (stage %d)", s), evo_stars(cr))
}
evo_card_class <- function(cr) { s <- evo_stage(cr); if (s < 1) NULL else paste0("evo-card evo-card-", s) }

# Game Boy sprites for evolved forms, made from the species' own sprite so
# every creature (and the plain ball) keeps its shape:
#   stage 1: body one shade darker, outline one pixel bolder
#   stage 2: dark body with light seams (a "final form"), bold outline, dotted glow
evo_body_end <- function(g) {
  n <- length(g)
  for (r in seq_len(n)) if (!any(grepl("[13]", g[r:n]))) return(r - 1L)
  n
}
evo_grid <- function(g) do.call(rbind, strsplit(g, ""))
evo_outer <- function(G, y, x) {
  for (d in list(c(1, 0), c(-1, 0), c(0, 1), c(0, -1))) {
    yy <- y + d[1]; xx <- x + d[2]
    if (yy < 1 || xx < 1 || yy > nrow(G) || xx > ncol(G) || G[yy, xx] == ".") return(TRUE)
  }
  FALSE
}
evo_recolor <- function(G, rows, map) {
  out <- G
  for (y in rows) for (x in seq_len(ncol(G))) {
    ch <- G[y, x]
    if (ch == "." || (ch == "0" && evo_outer(G, y, x))) next
    if (!is.null(map[[ch]])) out[y, x] <- map[[ch]]
  }
  out
}
evo_bold <- function(G, rows) {
  out <- G
  for (y in rows) for (x in seq_len(ncol(G))) {
    if (G[y, x] != ".") next
    for (d in list(c(1, 0), c(-1, 0), c(0, 1), c(0, -1))) {
      yy <- y + d[1]; xx <- x + d[2]
      if (yy %in% rows && xx >= 1 && xx <= ncol(G) && G[yy, xx] != ".") { out[y, x] <- "0"; break }
    }
  }
  out
}
evo_glow <- function(G, rows) {
  filled <- which(G[rows, , drop = FALSE] != ".", arr.ind = TRUE)
  if (!nrow(filled)) return(G)
  fy <- rows[filled[, 1]]; fx <- filled[, 2]
  out <- G
  for (y in seq_len(nrow(G))) for (x in seq_len(ncol(G))) {
    if (G[y, x] != "." || (x + y) %% 2 != 0) next
    if (min(abs(fy - y) + abs(fx - x)) == 2) out[y, x] <- "1"
  }
  out
}
evo_sprite_grid <- function(g, stage) {
  if (stage < 1 || !length(g)) return(g)
  rows <- seq_len(evo_body_end(g))
  G <- evo_grid(g)
  if (stage == 1) {
    G <- evo_bold(evo_recolor(G, rows, list("2" = "1")), rows)
  } else {
    G <- evo_glow(evo_bold(evo_recolor(G, rows, list("2" = "0", "0" = "2")), rows), rows)
  }
  apply(G, 1, paste, collapse = "")
}

# ---- Screens ---------------------------------------------------------
# After a game: the next creature that's ready asks to evolve
evo_offer_ui <- function(p) {
  sl <- evo_slots(p, asking = TRUE)
  if (!length(sl)) return(NULL)
  i  <- sl[1]
  cr <- evo_get(p, i)
  nxt <- evo_form_name(evo_kind(cr), evo_stage(cr) + 1)
  div(class = "evo-offer",
      div(class = "evo-offer-line", sprintf("What? %s is ready to evolve!", cr$name)),
      div(class = "evo-offer-sub",
          if (isTRUE(cr$custom)) sprintf("Lv %d: it reaches its %s form.", cr$level, if (evo_stage(cr) == 0) "evolved" else "final")
          else sprintf("Lv %d: it becomes %s.", cr$level, nxt)),
      tags$button(type = "button", class = "btn btn-sig evo-go",
                  onclick = sprintf("Shiny.setInputValue('evo_go', %d, {priority: 'event'})", i),
                  sprintf("Evolve %s", cr$name)),
      tags$button(type = "button", class = "btn btn-quiet evo-wait",
                  onclick = sprintf("Shiny.setInputValue('evo_wait', %d, {priority: 'event'})", i),
                  "Not yet"))
}

# Coach Center: who evolves next, and an Evolve button for anyone ready
evo_hub_ui <- function(p) {
  if (is.null(p)) return(NULL)
  crs <- c(list(p), p$bench %||% list())
  rows <- lapply(seq_along(crs), function(k) {
    cr <- crs[[k]]; i <- k - 1L
    if (!is.list(cr) || is.null(evo_kind(cr))) return(NULL)
    s <- evo_stage(cr); lv <- evo_next_level(cr)
    what <- if (is.na(lv)) "fully evolved"
            else if (isTRUE(cr$custom)) sprintf("%s form at Lv %d", if (s == 0) "evolved" else "final", lv)
            else sprintf("evolves into %s at Lv %d", evo_form_name(evo_kind(cr), s + 1), lv)
    div(class = "evo-row",
        span(strong(cr$name), if (length(crs) > 1) span(class = "evo-what", if (k == 1) " (active)" else " (bench)"), evo_badge(cr), span(class = "evo-what", paste0(" ", what))),
        if (evo_ready(cr))
          tags$button(type = "button", class = "btn btn-sig evo-go",
                      onclick = sprintf("Shiny.setInputValue('evo_go', %d, {priority: 'event'})", i),
                      "Evolve now"))
  })
  div(class = "card evo-hub", div(class = "who", "Evolutions"), rows)
}

# The evolution itself: the old and new forms flash back and forth, then
# the new one stays. Game Boy look uses the sprites; classic uses the names.
evo_scene_ui <- function(ev, gameboy = FALSE) {
  done <- identical(ev$phase, "done")
  from <- ev$from; to <- ev$to
  say1 <- sprintf("What? %s is evolving!", from$name)
  say2 <- c(ev$lines[1], ev$lines[-1])
  timer <- if (!done) tags$script(HTML(
    "(function(){var mq=window.matchMedia&&window.matchMedia('(prefers-reduced-motion: reduce)');",
    "setTimeout(function(){Shiny.setInputValue('evo_done', Date.now(), {priority:'event'});}, (mq&&mq.matches)?300:4300);})();"))
  cont <- if (done) tags$button(type = "button", class = if (gameboy) "btn evo-continue gb-evo-btn" else "btn btn-sig evo-continue",
                                onclick = "Shiny.setInputValue('evo_continue', Date.now(), {priority: 'event'})", "Continue")
          else tags$button(type = "button", class = "btn btn-quiet evo-skip",
                           onclick = "Shiny.setInputValue('evo_done', Date.now(), {priority: 'event'})", "Skip")
  if (gameboy && exists("gb_sprite_svg", mode = "function")) {
    old_svg <- HTML(gb_sprite_svg(gb_sprite_key(from), 4))
    new_svg <- HTML(gb_sprite_svg(gb_sprite_key(to), 4))
    return(div(class = "gb-screen evo-gb", gb_assets(), tags$style(HTML(evo_css)),
      div(class = "gb-field evo-field",
          div(class = paste("evo-stage", if (done) "evo-done" else "evo-flashing"),
              div(class = "evo-old", old_svg), div(class = "evo-new", new_svg))),
      if (done) gb_textbox(toupper(say2)) else gb_textbox(toupper(say1)),
      timer, div(class = "gb-result", cont)))
  }
  div(class = "card evo-classic", tags$style(HTML(evo_css)),
      div(class = "who", "Evolution"),
      div(class = paste("evo-stage evo-names", if (done) "evo-done" else "evo-flashing"),
          div(class = "evo-old", from$name), div(class = "evo-new", to$name, evo_badge(to))),
      div(class = "summary", lapply(if (done) say2 else say1, function(l) div(class = "lvl", l))),
      timer, cont)
}

evo_css <- "
.evo-stars { color: #ffd166; margin-left: 6px; letter-spacing: 1px; font-size: 0.85em; }
.evo-card-1 { border-left: 4px solid #ffd166 !important; }
.evo-card-2 { border-left: 4px solid #f28c28 !important; box-shadow: 0 0 10px rgba(242,140,40,0.35); }
.evo-offer { margin: 10px 0; padding: 10px 12px; border: 2px solid #ffd166; border-radius: 8px; }
.evo-offer-line { font-weight: 700; color: #ffd166; }
.evo-offer-sub { margin: 4px 0 8px; opacity: 0.85; }
.evo-offer .btn { margin: 4px 6px 0 0; }
.evo-hub .evo-row { display: flex; justify-content: space-between; align-items: center; gap: 8px; margin: 6px 0; }
.evo-hub .evo-what { opacity: 0.8; }
.evo-stage { position: relative; display: flex; justify-content: center; align-items: center; min-height: 170px; }
.evo-stage .evo-old, .evo-stage .evo-new { position: absolute; }
.evo-names { min-height: 90px; font-size: 28px; font-weight: 700; color: #ffd166; }
.evo-flashing .evo-old { animation: evo-out 4s steps(1) forwards; }
.evo-flashing .evo-new { opacity: 0; animation: evo-in 4s steps(1) forwards; }
.evo-done .evo-old { display: none; }
.evo-done .evo-new { animation: evo-pop 0.6s steps(4) 1; }
@keyframes evo-out {
  0%, 22%, 38%, 50%, 60%, 68%, 75%, 81%, 86%, 90%, 94%, 97% { opacity: 1; }
  18%, 32%, 45%, 56%, 65%, 72%, 78%, 84%, 88%, 92%, 95%, 98%, 100% { opacity: 0; }
}
@keyframes evo-in {
  0%, 22%, 38%, 50%, 60%, 68%, 75%, 81%, 86%, 90%, 94%, 97% { opacity: 0; }
  18%, 32%, 45%, 56%, 65%, 72%, 78%, 84%, 88%, 92%, 95%, 98%, 100% { opacity: 1; }
}
@keyframes evo-pop { 0% { transform: scale(1.25); } 100% { transform: scale(1); } }
.evo-gb .evo-field { min-height: 200px; justify-content: center; }
.evo-gb .evo-flashing .gb-sprite { filter: brightness(0.7); }
.evo-gb .gb-result .evo-continue, .evo-gb .gb-result .evo-skip { display: block; width: 100%; margin: 10px 0 0;
  padding: 12px 10px; font-family: inherit; font-size: 10px; background: var(--gb3); color: var(--gb0);
  border: 3px solid var(--gb0); border-radius: 4px; }
.gb-result .evo-offer { border-color: var(--gb3, #ffd166); }
.gb-result .evo-offer-line, .gb-result .evo-offer-sub { color: var(--gb3, #ffd166); font-size: 9px; line-height: 15px; font-weight: normal; }
.gb-result .evo-offer .btn { font-family: inherit; font-size: 9px; background: var(--gb3); color: var(--gb0);
  border: 3px solid var(--gb0); border-radius: 4px; padding: 10px; }
@media (prefers-reduced-motion: reduce) {
  .evo-flashing .evo-old, .evo-flashing .evo-new, .evo-done .evo-new { animation: none; }
  .evo-flashing .evo-new { opacity: 0; }
}
"

# ---- Server side -----------------------------------------------------
# save(): app.R's save_game
evo_server <- function(input, output, rv, save) {
  # the stars, card edges and the offer box need their styles on every screen
  insertUI("head", "beforeEnd", tags$style(HTML(evo_css)), immediate = TRUE)
  output$evo_offer <- renderUI({
    req(!is.null(rv$winner), rv$player)
    evo_offer_ui(rv$player)
  })
  output$evo_hub <- renderUI({
    req(rv$player)
    if (!length(c(list(rv$player), rv$player$bench %||% list()))) return(NULL)
    evo_hub_ui(rv$player)
  })
  output$evo_scene <- renderUI({
    req(rv$stage == "evolve", rv$evo)
    gameboy <- exists("gb_on", mode = "function") && isTRUE(get0("GB_ON", ifnotfound = FALSE)) && gb_on(rv)
    evo_scene_ui(rv$evo, gameboy)
  })

  observeEvent(input$evo_go, {
    p <- rv$player
    i <- suppressWarnings(as.integer(input$evo_go))
    if (identical(rv$stage, "evolve") || !evo_valid_slot(p, i)) return()
    cr <- evo_get(p, i)
    if (!evo_ready(cr)) return()
    # the 2v2 field still shows the pre-game copies, so nothing there is touched
    r <- evo_apply(cr)
    p <- evo_set(p, i, r$cr)
    rv$player <- p
    save(p)
    rv$evo <- list(from = r$from, to = r$cr, lines = r$lines, slot = i, back = rv$stage, phase = "flash")
    rv$stage <- "evolve"
  })
  observeEvent(input$evo_wait, {
    p <- rv$player
    i <- suppressWarnings(as.integer(input$evo_wait))
    if (!evo_valid_slot(p, i)) return()
    cr <- evo_get(p, i)
    if (!evo_ready(cr)) return()
    cr$evo_hold <- cr$level
    p <- evo_set(p, i, cr)
    rv$player <- p
    save(p)
  })
  observeEvent(input$evo_done, {
    if (!identical(rv$stage, "evolve") || is.null(rv$evo)) return()
    ev <- rv$evo; ev$phase <- "done"; rv$evo <- ev
  })
  observeEvent(input$evo_continue, {
    if (!identical(rv$stage, "evolve") || is.null(rv$evo)) return()
    back <- rv$evo$back %||% "hub"
    rv$evo <- NULL
    rv$stage <- back
  })
}
