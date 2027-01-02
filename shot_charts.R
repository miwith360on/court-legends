# ============================================================
# Court Legends  -  Shot charts (its own module)
#
# A heat map for every creature on your squad, on the Player Stats screen:
# where its shots come from and how often they fall.
#
# The court is split into five spots, picked by the move that took the shot:
#   At the rim   Drive, Pump Fake, and signature drives and slams (Posterizer,
#                Ankle Breaker, Blur Step, Putback Slam, Death Roll...)
#   Paint        Floater, Hook Shot
#   Mid-range    Jumper, Fadeaway, and any 2-point signature jumper
#   Three        Three, Step-Back Three, Bank Shot (and any 3-point signature)
#   Deep         Deep Three (and any signature worth 4 or more)
# A blocked shot counts as a miss. Steals, turnovers and rests aren't shots,
# so they don't count.
#
# Colors: blue spots are cold, red spots are hot, gray is in between:
#   under 30%, 30-40%, 40-50%, 50-60%, 60% and up. A spot with no shots yet
#   stays dark. Each spot shows its make rate and made/tries; hover or long
#   press a spot for the full line. A small table under each chart gives the
#   same numbers plus each spot's share of the creature's shots.
#
# What counts: your creatures' shots in single-player games, 1v1 and 2v2
# (wild creatures, trainers, gyms, the league, rivals, combo plays). Online
# games (multiplayer.R) don't count in this version, and neither do the win
# bar's "what if" runs or the balance simulator. The CPU's shots aren't kept.
#
# Where it's kept: on each creature, in its save (field sh_zones), so the chart
# follows the creature when you swap it in, put it on the bench or evolve it.
# A new recruit starts with an empty chart.
#
# How it plugs in: this file wraps resolve_possession() to count each shot,
# and the Player Stats screen in app.R calls sh_card(). It never uses the dice,
# so no roll changes, and it never changes a battle. Take this file away and
# the charts disappear; the counts stay in the save, out of sight.
# ============================================================

SH_ZONES <- c("Rim", "Paint", "Mid", "Three", "Deep")
SH_NAMES <- c(Rim = "At the rim", Paint = "Paint", Mid = "Mid-range", Three = "Three", Deep = "Deep")

# Learned and starting moves, by where they're shot from (Claude's picks)
SH_MOVE_ZONE <- list(
  Drive = "Rim", `Pump Fake` = "Rim",
  Floater = "Paint", `Hook Shot` = "Paint",
  Jumper = "Mid", Fadeaway = "Mid",
  Three = "Three", `Step-Back Three` = "Three"
)

# Color bins for the make rate (Claude's picks): blue cold, gray even, red hot
SH_BINS <- list(
  list(top = 0.30, fill = "#2f6fd0", label = "under 30%"),
  list(top = 0.40, fill = "#5b93de", label = "30-40%"),
  list(top = 0.50, fill = "#4a4f59", label = "40-50%"),
  list(top = 0.60, fill = "#e2714f", label = "50-60%"),
  list(top = Inf,  fill = "#d23c2a", label = "60%+")
)
SH_EMPTY <- "#262a32"
SH_HOT_MIN <- 5   # shots a spot needs before it can be called the hottest (Claude's pick)

`%||%` <- get0("%||%", ifnotfound = function(a, b) if (is.null(a)) b else a)

# ---- Which spot a shot came from -----------------------------------------
sh_zone <- function(cr, off_move) {
  off_move <- as.character(off_move %||% "")
  if (identical(off_move, "Sig")) {
    s <- sig_moves[[kind_of(cr)]]
    if (is.null(s)) return(NULL)
    pts <- s$pts %||% 2
    if (pts >= 4) return("Deep")
    if (pts == 3) return("Three")
    return(if (identical(s$stat, "shooting")) "Mid" else "Rim")
  }
  if (identical(off_move, "Rest")) return(NULL)
  z <- SH_MOVE_ZONE[[off_move]]
  if (!is.null(z)) return(z)
  # A learned move from a newer loadout: read it like the move it's based on
  lm <- lo_call("lo_move", NULL, off_move)
  like <- if (!is.null(lm)) lm$like %||% "Jumper" else "Jumper"   # unknown moves play as a jumper
  if (!is.null(lm) && (lm$pts %||% 2) >= 3) return("Three")
  SH_MOVE_ZONE[[like]] %||% "Mid"
}

# Only real single-player games count: a live game session (or a test one),
# not the win bar's scratch runs, online games or scripts outside the game.
sh_counting <- function() {
  s <- shiny::getDefaultReactiveDomain()
  inherits(s, c("ShinySession", "session_proxy", "MockShinySession"))
}

sh_mine <- function(cr) is.list(cr) && is.null(cr$persona)   # CPU creatures have a personality; yours don't

# Add one shot to the shooter in a possession's result
sh_note <- function(r, att, def, off_move) {
  made <- r$made
  if (!(isTRUE(made) || identical(made, FALSE))) return(r)   # no shot (steal, turnover, rest)
  if (!sh_mine(att) || sh_mine(def)) return(r)              # only your creature shooting on the CPU
  if (!sh_counting()) return(r)
  z <- sh_zone(att, off_move)
  a <- r$att
  if (is.null(z) || !is.list(a)) return(r)
  tab <- a$sh_zones %||% list()
  cell <- tab[[z]] %||% list(a = 0, m = 0)
  cell$a <- (cell$a %||% 0) + 1
  cell$m <- (cell$m %||% 0) + (if (isTRUE(made)) 1 else 0)
  tab[[z]] <- cell
  a$sh_zones <- tab
  r$att <- a
  r
}

if (!isTRUE(attr(resolve_possession, "sh_wrapped"))) {
  sh_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- sh_base_possession(att, def, off_move, def_move)
    tryCatch(sh_note(r, att, def, off_move), error = function(e) r)
  }
  attr(resolve_possession, "sh_wrapped") <- TRUE
}

# ---- Reading a creature's chart -------------------------------------------
sh_table <- function(cr) {
  tab <- cr$sh_zones %||% list()
  a <- vapply(SH_ZONES, function(z) as.numeric(tab[[z]]$a %||% 0)[1], 0)
  m <- vapply(SH_ZONES, function(z) as.numeric(tab[[z]]$m %||% 0)[1], 0)
  a[is.na(a)] <- 0; m[is.na(m)] <- 0
  m <- pmin(m, a)
  data.frame(zone = SH_ZONES, name = unname(SH_NAMES[SH_ZONES]), tries = a, made = m,
             pct = ifelse(a > 0, m / a, NA), share = if (sum(a) > 0) a / sum(a) else 0,
             stringsAsFactors = FALSE, row.names = NULL)
}

sh_fill <- function(pct, tries) {
  if (tries <= 0 || is.na(pct)) return(SH_EMPTY)
  for (b in SH_BINS) if (pct < b$top) return(b$fill)
  SH_BINS[[length(SH_BINS)]]$fill
}

sh_pct <- function(x) if (is.na(x)) "-" else sprintf("%d%%", round(100 * x))

# ---- The court (a half court, 6 px to the foot, basket at the top) ---------
# 50 ft wide x 47 ft deep. Three-point line 22 ft in the corners, 23.75 ft up top.
# Deep starts 30 ft from the basket (Claude's pick).
SH_W <- 300; SH_H <- 282; SH_BX <- 150; SH_BY <- 31.5

sh_svg <- function(t, id) {
  row <- function(z) t[t$zone == z, ]
  title_of <- function(z) {
    x <- row(z)
    if (x$tries == 0) sprintf("%s: no shots yet", x$name)
    else sprintf("%s: %d of %d (%s), %s of its shots", x$name, round(x$made), round(x$tries), sh_pct(x$pct), sh_pct(x$share))
  }
  fill_of <- function(z) { x <- row(z); sh_fill(x$pct, x$tries) }
  shape <- function(z, tag) {
    sprintf('<g class="sh-zone">%s<title>%s</title></g>', sprintf(tag, fill_of(z)), htmltools::htmlEscape(title_of(z)))
  }
  label <- function(z, x, y) {
    r <- row(z)
    if (r$tries == 0) return(sprintf('<text x="%g" y="%g" class="sh-t2">-</text>', x, y))
    sprintf('<text x="%g" y="%g" class="sh-t1">%s</text><text x="%g" y="%g" class="sh-t2">%d/%d</text>',
            x, y, sh_pct(r$pct), x, y + 13, round(r$made), round(r$tries))
  }
  clip <- paste0("shclip_", id)
  arc_y <- SH_BY + sqrt(142.5^2 - 132^2)   # where the corner three meets the arc
  three_path <- sprintf("M18,0 L18,%.1f A142.5,142.5 0 0 0 282,%.1f L282,0 Z", arc_y, arc_y)
  paste0(
    sprintf('<svg class="sh-court" viewBox="0 0 %d %d" role="img" aria-label="%s">', SH_W, SH_H,
            htmltools::htmlEscape(paste(vapply(SH_ZONES, title_of, ""), collapse = ". "))),
    sprintf('<defs><clipPath id="%s"><rect x="0" y="0" width="%d" height="%d" rx="6"/></clipPath></defs>', clip, SH_W, SH_H),
    sprintf('<g clip-path="url(#%s)">', clip),
    # zones, from the outside in (each one sits on top of the one around it)
    shape("Deep",  sprintf('<rect x="0" y="0" width="%d" height="%d" fill="%%s"/>', SH_W, SH_H)),
    shape("Three", sprintf('<circle cx="%g" cy="%g" r="180" fill="%%s"/>', SH_BX, SH_BY)),
    shape("Mid",   sprintf('<path d="%s" fill="%%s"/>', three_path)),
    shape("Paint", '<rect x="102" y="0" width="96" height="114" fill="%s"/>'),
    shape("Rim",   sprintf('<circle cx="%g" cy="%g" r="36" fill="%%s"/>', SH_BX, SH_BY)),
    # spot edges, thin and in the court's own color, so the spots read apart
    sprintf('<circle cx="%g" cy="%g" r="180" class="sh-edge"/>', SH_BX, SH_BY),
    sprintf('<path d="%s" class="sh-line"/>', three_path),
    '<rect x="102" y="0" width="96" height="114" class="sh-line"/>',
    '<path d="M114,114 A36,36 0 0 0 186,114" class="sh-line"/>',
    sprintf('<circle cx="%g" cy="%g" r="36" class="sh-edge"/>', SH_BX, SH_BY),
    '<line x1="132" y1="24" x2="168" y2="24" class="sh-line"/>',
    sprintf('<circle cx="%g" cy="%g" r="4.5" class="sh-line"/>', SH_BX, SH_BY),
    sprintf('<path d="M114,%d A36,36 0 0 1 186,%d" class="sh-line"/>', SH_H, SH_H),
    sprintf('<rect x="0.5" y="0.5" width="%d" height="%d" rx="6" class="sh-line"/>', SH_W - 1, SH_H - 1),
    '</g>',
    label("Rim", 150, 50), label("Paint", 150, 88), label("Mid", 150, 146),
    label("Three", 150, 190), label("Deep", 150, 244),
    '</svg>')
}

sh_css <- "
#cl_stats .sh-legend { display: flex; flex-wrap: wrap; gap: 6px 10px; margin: 8px 0 2px 0; font-size: 11px; color: #9aa4b2; }
#cl_stats .sh-key { display: inline-flex; align-items: center; gap: 4px; }
#cl_stats .sh-sw { width: 12px; height: 12px; border-radius: 3px; display: inline-block; }
#cl_stats .sh-mon { border-top: 1px solid #2d333d; padding: 10px 0 6px 0; }
#cl_stats .sh-mon:first-of-type { border-top: none; }
#cl_stats .sh-court { width: 100%; max-width: 320px; display: block; margin: 8px auto 6px auto; }
#cl_stats .sh-court .sh-line { fill: none; stroke: #c9d1d9; stroke-opacity: .55; stroke-width: 1.5; }
#cl_stats .sh-court .sh-edge { fill: none; stroke: #1f232b; stroke-width: 2; }
#cl_stats .sh-court text { text-anchor: middle; fill: #ffffff; paint-order: stroke; stroke: #14161c; stroke-width: 2.5px;
                           stroke-linejoin: round; font-family: 'Segoe UI', sans-serif; pointer-events: none; }
#cl_stats .sh-court .sh-t1 { font-size: 15px; font-weight: 800; }
#cl_stats .sh-court .sh-t2 { font-size: 11px; font-weight: 600; }
#cl_stats .sh-zone:hover { opacity: .85; }
#cl_stats .sh-grid { display: grid; grid-template-columns: 1.6fr 1fr 0.8fr 0.8fr; gap: 2px 8px; font-size: 12px; max-width: 320px; margin: 0 auto; }
#cl_stats .sh-grid .sh-h { color: #9aa4b2; font-size: 11px; }
#cl_stats .sh-grid .sh-n { text-align: right; font-variant-numeric: tabular-nums; }
"

sh_legend <- function() {
  div(class = "sh-legend",
      span("Make rate:"),
      lapply(SH_BINS, function(b) span(class = "sh-key", span(class = "sh-sw", style = sprintf("background:%s;", b$fill)), b$label)),
      span(class = "sh-key", span(class = "sh-sw", style = sprintf("background:%s; outline:1px solid #4a4f59;", SH_EMPTY)), "no shots"))
}

sh_summary <- function(t) {
  n <- sum(t$tries)
  fg <- sum(t$made) / n
  fav <- t[which.max(t$tries), ]
  ok <- t[t$tries >= SH_HOT_MIN, ]
  hot <- if (nrow(ok)) ok[which.max(ok$pct), ] else NULL
  paste(c(sprintf("%d shots, %s made", round(n), sh_pct(fg)),
          sprintf("favorite spot: %s (%s of shots)", fav$name, sh_pct(fav$share)),
          if (!is.null(hot)) sprintf("hottest: %s (%s)", hot$name, sh_pct(hot$pct))),
        collapse = "  |  ")
}

sh_creature <- function(cr, i, active = FALSE) {
  t <- sh_table(cr)
  head <- div(class = "cls-row",
              span(strong(cr$name %||% "Creature"), if (active) span(class = "cls-tag", "Active")),
              span(sprintf("Lv %d", round(as.numeric(cr$level %||% 1)))))
  if (sum(t$tries) == 0)
    return(div(class = "sh-mon", head, div(class = "cls-muted", "No shots yet. Play a game with it to start its chart.")))
  cells <- unlist(lapply(seq_len(nrow(t)), function(k) {
    x <- t[k, ]
    list(span(x$name),
         span(class = "sh-n", if (x$tries > 0) sprintf("%d/%d", round(x$made), round(x$tries)) else "-"),
         span(class = "sh-n", sh_pct(x$pct)),
         span(class = "sh-n", if (x$tries > 0) sh_pct(x$share) else "-"))
  }), recursive = FALSE)
  div(class = "sh-mon",
      head,
      div(class = "cls-sub", sh_summary(t)),
      HTML(sh_svg(t, i)),
      div(class = "sh-grid",
          span(class = "sh-h", "Spot"), span(class = "sh-h sh-n", "Made"),
          span(class = "sh-h sh-n", "Rate"), span(class = "sh-h sh-n", "Share"),
          cells))
}

# The Player Stats card: one chart per creature on the squad, active first
sh_card <- function(p) {
  if (is.null(p)) return(NULL)
  bench <- Filter(function(cr) is.list(cr) && !is.null(cr$name), p$bench %||% list())
  squad <- c(list(p), bench)
  div(class = "cls-card",
      tags$style(HTML(sh_css)),
      div(class = "cls-kicker", "Shot charts"),
      div(class = "cls-sub", "Where each creature's shots come from and how often they fall, in single-player games."),
      sh_legend(),
      lapply(seq_along(squad), function(i) sh_creature(squad[[i]], i, active = i == 1)))
}
