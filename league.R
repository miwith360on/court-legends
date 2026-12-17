# ============================================================
# Court Legends  -  League season and playoffs (its own module)
#
# The Legends League. Six teams: you and five CPU coaches.
#   - The League Office is in Riverside (the purple building on the
#     east side of town). Walk in and sign up.
#   - Regular season: 10 weeks. You play every other team twice, one
#     game a week, first to 11, 1v1 with your active creature. Swap
#     who's active at any Coach Center between games.
#   - The other two games each week are played out by the AI with the
#     same battle engine you use (same moves, same stamina, same odds),
#     so upsets happen and the standings move.
#   - Standings: wins first, then point difference.
#   - Top 4 make the playoffs. Semifinals 1 vs 4 and 2 vs 3 (first to 11),
#     then the Final (first to 15). Lose once and you're out.
#   - Rewards: normal trainer coins and XP for every game, +100 coins
#     for each playoff win, +300 coins and a trophy for the title.
#   - Then start the next season. Your trophies stay.
#
# Fair play: CPU teams are built with make_cpu() like every trainer,
# at your level plus a small team bonus, and evolve by the same rule.
# No difficulty settings, no stat caps, no special treatment.
#
# The league lives in the save as p$league (moves with your active
# creature like coins and badges). If this file is missing or breaks,
# the League Office isn't there and the game runs as before.
# ============================================================

LG_WEEKS        <- 10     # regular season games (double round robin, 6 teams)
LG_TARGET       <- 11     # regular season and semifinals
LG_FINAL_TARGET <- 15
LG_PLAYOFF_TEAMS <- 4
LG_REWARD       <- list(playoff_win = 100, title = 300)

# The five CPU teams. bonus = levels above (or below) your creature.
LG_TEAMS <- list(
  bombers  = list(name = "Blacktop Bombers",     coach = "Coach Tess",  kind = "Blazehoop",
                  style = "shooter", persona = "Gunner",  bonus = 1, color = "#f28c28",
                  blurb = "Shooters. They live behind the arc."),
  rapids   = list(name = "Riverside Rapids",     coach = "Coach Marlo", kind = "Zoomander",
                  style = "speed",   persona = "Slasher", bonus = 1, color = "#3d6fb6",
                  blurb = "Fast. They drive and they gamble for steals."),
  roughnecks = list(name = "Route 1 Roughnecks", coach = "Coach Duke",  kind = "Dunkadon",
                  style = NULL,      persona = "Grinder", bonus = 0, color = "#7f77dd",
                  blurb = "Big and patient. Duke studies your habits."),
  boars    = list(name = "Glass Alley Boars",    coach = "Coach Gus",   kind = "Glasshog",
                  style = NULL,      persona = "Hothead", bonus = 0, color = "#9aa4b2",
                  blurb = "Wild. They crash the glass and play loose."),
  rattlers = list(name = "Rookie Town Rattlers", coach = "Coach Vee",   kind = "Rimrattler",
                  style = NULL,      persona = "Clutch",  bonus = -1, color = "#3fb950",
                  blurb = "Young, but they save their best for crunch time.")
)
LG_YOU <- "you"

# The league travels with your active creature, like coins and badges
COACH_FIELDS <- unique(c(COACH_FIELDS, "league"))

# ---- The League Office in Riverside ------------------------------
# G = its walls, e = its door. Patched into the map here so app.R's
# map stays as it was when this file is missing.
local({
  rows <- RIVERSIDE
  put <- function(r, c0, s) { substr(rows[r], c0, c0 + nchar(s) - 1) <- s; rows[r] }
  rows[10] <- put(10, 16, "GGGG")
  rows[11] <- put(11, 16, "GGGG")
  rows[12] <- put(12, 16, "GGGG")
  rows[13] <- put(13, 16, "GeGG")
  MAPS$riverside$m <<- to_matrix(rows)
})
buildings$G <- list(door = "e", roof = "#7f77dd", label = "League Office")
DOORS    <- unlist(lapply(buildings, `[[`, "door"))
WALKABLE <- unique(c(WALKABLE, "e"))

# ---- Names ------------------------------------------------------
lg_team <- function(id) LG_TEAMS[[id]]
lg_name <- function(id, short = FALSE) {
  if (identical(id, LG_YOU)) return(if (short) "You" else "Your squad")
  t <- lg_team(id)
  if (is.null(t)) return(id)
  if (short) sub("^.* ", "", t$name) else t$name
}

# ---- A new season --------------------------------------------------
# Circle method: 6 teams, 5 rounds where everyone plays once,
# then the same 5 rounds again.
lg_schedule <- function(ids) {
  n <- length(ids); half <- n / 2
  rounds <- list(); x <- ids
  for (r in seq_len(n - 1)) {
    rounds[[r]] <- lapply(seq_len(half), function(i) c(x[i], x[n + 1 - i]))
    x <- c(x[1], x[n], x[2:(n - 1)])   # keep the first, rotate the rest
  }
  c(rounds, lapply(rounds, function(rd) lapply(rd, rev)))[seq_len(LG_WEEKS)]
}

lg_new_season <- function(old = NULL) {
  ids <- sample(c(LG_YOU, names(LG_TEAMS)))
  list(season = (old$season %||% 0) + 1,
       week = 1, phase = "season",
       ids = ids, weeks = lg_schedule(ids),
       res = list(),
       seeds = character(0), champ = NULL, out = FALSE,
       titles = old$titles %||% 0,
       history = old$history %||% list())
}

# ---- Standings -----------------------------------------------------
lg_standings <- function(lg) {
  ids <- lg$ids
  w <- l <- pf <- pa <- setNames(numeric(length(ids)), ids)
  for (g in lg$res) {
    if (!identical(g$kind, "season")) next
    a <- g$a; b <- g$b
    pf[a] <- pf[a] + g$as; pa[a] <- pa[a] + g$bs
    pf[b] <- pf[b] + g$bs; pa[b] <- pa[b] + g$as
    if (g$as > g$bs) { w[a] <- w[a] + 1; l[b] <- l[b] + 1 } else { w[b] <- w[b] + 1; l[a] <- l[a] + 1 }
  }
  st <- data.frame(id = ids, w = as.numeric(w), l = as.numeric(l), pf = as.numeric(pf), pa = as.numeric(pa),
                   stringsAsFactors = FALSE)
  st$diff <- st$pf - st$pa
  st[order(-st$w, -st$diff, -st$pf, st$id), , drop = FALSE]
}
lg_record <- function(lg, id = LG_YOU) {
  st <- lg_standings(lg); r <- st[st$id == id, ]
  list(w = r$w, l = r$l, place = which(st$id == id))
}
lg_ord <- function(n) {
  suf <- if (n %% 100 %in% 11:13) "th" else switch(as.character(n %% 10), "1" = "st", "2" = "nd", "3" = "rd", "th")
  paste0(n, suf)
}

# ---- Who you play next ----------------------------------------------
# list(kind = "season" | "semi" | "final", opp, target, label) or NULL
lg_next_game <- function(lg) {
  if (is.null(lg)) return(NULL)
  if (identical(lg$phase, "season") && lg$week <= LG_WEEKS) {
    for (g in lg$weeks[[lg$week]]) if (LG_YOU %in% g)
      return(list(kind = "season", opp = setdiff(g, LG_YOU), target = LG_TARGET,
                  label = sprintf("Week %d", lg$week)))
  }
  if (identical(lg$phase, "playoffs") && !isTRUE(lg$out)) {
    if (is.null(lg$final)) {
      for (s in lg$semis) if (LG_YOU %in% s)
        return(list(kind = "semi", opp = setdiff(s, LG_YOU), target = LG_TARGET, label = "Semifinal"))
    } else if (LG_YOU %in% lg$final) {
      return(list(kind = "final", opp = setdiff(lg$final, LG_YOU), target = LG_FINAL_TARGET, label = "The Final"))
    }
  }
  NULL
}

# ---- CPU teams (same make_cpu as every trainer) ------------------------
lg_level <- function(p, id, kind) {
  extra <- switch(kind, semi = 1, final = 2, 0)
  max(1, (p$level %||% 1) + (lg_team(id)$bonus %||% 0) + extra)
}
lg_cpu <- function(p, id, kind = "season") {
  t <- lg_team(id)
  cpu <- make_cpu(lg_level(p, id, kind), kind = t$kind, style = t$style)
  cpu$persona <- t$persona
  cpu <- ds_call("ds_cpu_setup", cpu, cpu, NULL)
  cpu <- lo_call("lo_cpu", cpu, cpu)
  cpu
}

# A CPU vs CPU game, played possession by possession with the real engine
lg_sim_game <- function(p, a, b, kind = "season", target = LG_TARGET) {
  t <- list(lg_cpu(p, a, kind), lg_cpu(p, b, kind))
  for (i in 1:2) { t[[i]]$points <- 0; t[[i]]$stamina <- t[[i]]$max_stamina; t[[i]]$sig_used <- FALSE }
  ball <- sample(1:2, 1)
  for (n in 1:600) {
    o <- ball; d <- 3 - ball
    att <- t[[o]]; def <- t[[d]]
    om <- cpu_pick(att, def, list(my = att$points, opp = def$points, target = target))
    dm <- cpu_def_pick(def, list(my = def$points, opp = att$points, target = target))
    dm <- ds_call("ds_cpu_def", dm, def, dm)
    r  <- resolve_possession(att, def, as.character(om), as.character(dm))
    t[[o]] <- r$att
    t[[d]] <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
    if (identical(as.character(om), "Sig")) t[[o]]$sig_used <- TRUE
    if (t[[o]]$points >= target) break
    if (!isTRUE(r$oreb)) ball <- d
  }
  as <- t[[1]]$points; bs <- t[[2]]$points
  if (as == bs) { if (runif(1) < 0.5) as <- as + 1 else bs <- bs + 1 }   # never happens in practice
  list(a = a, b = b, as = as, bs = bs)
}

lg_add <- function(lg, g, kind, week = NULL) {
  g$kind <- kind; g$week <- week %||% lg$week
  lg$res[[length(lg$res) + 1]] <- g
  lg
}
lg_winner <- function(g) if (g$as > g$bs) g$a else g$b
lg_line <- function(g) {
  w <- lg_winner(g); l <- if (identical(w, g$a)) g$b else g$a
  sprintf("%s %d, %s %d", lg_name(w), max(g$as, g$bs), lg_name(l), min(g$as, g$bs))
}

# ---- Moving the season along -----------------------------------------
# Season over: seed the top 4. Missed the playoffs: play them all out now.
lg_to_playoffs <- function(lg, p) {
  st <- lg_standings(lg)
  lg$seeds <- st$id[seq_len(LG_PLAYOFF_TEAMS)]
  lg$semis <- list(lg$seeds[c(1, 4)], lg$seeds[c(2, 3)])
  lg$phase <- "playoffs"
  lg$out <- !(LG_YOU %in% lg$seeds)
  lg$final <- NULL
  if (lg$out) {
    for (s in lg$semis) lg <- lg_add(lg, lg_sim_game(p, s[1], s[2], "semi"), "semi")
    lg <- lg_finish_semis(lg, p)
  }
  lg
}
lg_finish_semis <- function(lg, p) {
  sr <- Filter(function(g) identical(g$kind, "semi"), lg$res)
  lg$final <- vapply(lg$semis, function(s) {
    g <- Filter(function(x) setequal(c(x$a, x$b), s), sr)[[1]]
    lg_winner(g)
  }, character(1))
  if (!(LG_YOU %in% lg$final)) {
    f <- lg_sim_game(p, lg$final[1], lg$final[2], "final", LG_FINAL_TARGET)
    lg <- lg_add(lg, f, "final")
    lg <- lg_crown(lg, lg_winner(f))
  }
  lg
}
lg_crown <- function(lg, champ) {
  lg$champ <- champ
  lg$phase <- "done"
  me <- lg_record(lg)
  lg$history[[length(lg$history) + 1]] <- list(season = lg$season, champ = champ,
                                               w = me$w, l = me$l, place = me$place,
                                               title = identical(champ, LG_YOU))
  if (identical(champ, LG_YOU)) lg$titles <- (lg$titles %||% 0) + 1
  lg
}

# Called from end_battle() in app.R after a league game.
# p = you after the game, cpu = their creature. Returns list(p, lines).
lg_after_battle <- function(p, game, cpu, won) {
  lg <- p$league
  if (is.null(lg) || is.null(game)) return(list(p = p, lines = character(0)))
  me <- list(a = LG_YOU, b = game$opp, as = p$points %||% 0, bs = cpu$points %||% 0)
  if (me$as == me$bs) { if (won) me$as <- me$as + 1 else me$bs <- me$bs + 1 }
  lines <- character(0)
  opp <- lg_name(game$opp)

  if (game$kind == "season") {
    lg <- lg_add(lg, me, "season")
    around <- character(0)
    for (g in lg$weeks[[lg$week]]) if (!(LG_YOU %in% g)) {
      s <- lg_sim_game(p, g[1], g[2])
      lg <- lg_add(lg, s, "season")
      around <- c(around, lg_line(s))
    }
    rec <- lg_record(lg)
    lines <- c(sprintf("LEAGUE: %s %d-%d vs %s. You're %d-%d, %s place.",
                       if (won) "Win" else "Loss", me$as, me$bs, opp, rec$w, rec$l, lg_ord(rec$place)),
               if (length(around)) paste("Around the league:", paste(around, collapse = " | ")))
    lg$week <- lg$week + 1
    if (lg$week > LG_WEEKS) {
      lg <- lg_to_playoffs(lg, p)
      lines <- c(lines, if (isTRUE(lg$out))
        sprintf("Season over. You finished %s and missed the playoffs. %s won the title.", lg_ord(rec$place), lg_name(lg$champ))
      else sprintf("SEASON OVER! You finished %s and you're in the PLAYOFFS. Semifinal vs %s.",
                   lg_ord(lg_record(lg)$place), lg_name(setdiff(Filter(function(s) LG_YOU %in% s, lg$semis)[[1]], LG_YOU))))
    }
  } else if (game$kind == "semi") {
    lg <- lg_add(lg, me, "semi")
    other <- Filter(function(s) !(LG_YOU %in% s), lg$semis)[[1]]
    s <- lg_sim_game(p, other[1], other[2], "semi")
    lg <- lg_add(lg, s, "semi")
    lines <- sprintf("PLAYOFFS: %s %d-%d vs %s in the semifinal. Other semi: %s.",
                     if (won) "Win" else "Loss", me$as, me$bs, opp, lg_line(s))
    if (won) {
      p$coins <- p$coins + LG_REWARD$playoff_win
      lines <- c(lines, sprintf("+%d playoff coins. You're in THE FINAL vs %s, first to %d!",
                                LG_REWARD$playoff_win, lg_name(lg_winner(s)), LG_FINAL_TARGET))
    } else lg$out <- TRUE
    lg <- lg_finish_semis(lg, p)
    if (!won) lines <- c(lines, sprintf("Your season is over. %s won the title.", lg_name(lg$champ)))
  } else if (game$kind == "final") {
    lg <- lg_add(lg, me, "final")
    if (won) {
      p$coins <- p$coins + LG_REWARD$playoff_win + LG_REWARD$title
      lg <- lg_crown(lg, LG_YOU)
      lines <- sprintf("LEAGUE CHAMPIONS! You beat %s %d-%d in the Final. +%d coins and the Season %d trophy (%d total).",
                       opp, me$as, me$bs, LG_REWARD$playoff_win + LG_REWARD$title, lg$season, lg$titles)
    } else {
      lg$out <- TRUE
      lg <- lg_crown(lg, game$opp)
      lines <- sprintf("So close. %s won the Final %d-%d. Runner-up in Season %d.", opp, me$bs, me$as, lg$season)
    }
  }
  p$league <- lg
  list(p = p, lines = lines)
}

# ---- Bits app.R asks for ------------------------------------------------
# Is the battle on screen a league game? (rv$lg_game is set when it starts,
# and the CPU carries the same tag, so an old one never leaks into another battle)
lg_active <- function(rv) {
  g <- rv$lg_game
  !is.null(g) && identical(rv$cpu$lg_tag, g$tag)
}
lg_banner <- function(rv) {
  g <- rv$lg_game
  div(class = "boss", style = "color:#9d97ea",
      sprintf("LEGENDS LEAGUE %s: %s (%s)  |  First to %d",
              toupper(g$label), lg_team(g$opp)$coach, lg_name(g$opp), g$target))
}
lg_door_line <- function(p) {
  if (is.null(p)) return("League Office: Come back when you have a creature, coach.")
  lg <- p$league
  if (is.null(lg))
    return(sprintf("League Office: Welcome to the Legends League! Six teams, %d games, and the top %d make the playoffs. Head inside?",
                   LG_WEEKS, LG_PLAYOFF_TEAMS))
  g <- lg_next_game(lg)
  if (!is.null(g)) {
    r <- lg_record(lg)
    return(sprintf("League Office: Season %d, %s is up vs %s. You're %d-%d. Head inside?",
                   lg$season, g$label, lg_name(g$opp), r$w, r$l))
  }
  if (identical(lg$phase, "done"))
    return(sprintf("League Office: Season %d is in the books. %s are the champs. Head inside?", lg$season, lg_name(lg$champ)))
  "League Office: Head inside?"
}

# ---- The League Office screen ---------------------------------------
lg_ui <- function() tagList(uiOutput("lg_screen"))

lg_css <- tags$style(HTML("
.lg-table { width: 100%; border-collapse: collapse; font-size: 14px; margin: 6px 0; }
.lg-table th { color: #9aa4b2; font-weight: 600; text-align: left; padding: 4px 6px; border-bottom: 1px solid #3a3f4a; font-size: 12px; }
.lg-table td { padding: 5px 6px; border-bottom: 1px solid #2a2f38; }
.lg-table tr.lg-you td { color: #ffd166; font-weight: 700; }
.lg-table tr.lg-cut td { border-bottom: 2px dashed #f28c28; }
.lg-dot { display: inline-block; width: 10px; height: 10px; border-radius: 50%; margin-right: 6px; }
.lg-bracket { display: flex; gap: 10px; flex-wrap: wrap; }
.lg-match { background: #14161c; border: 1px solid #3a3f4a; border-radius: 8px; padding: 6px 10px; min-width: 200px; flex: 1; }
.lg-match .lg-t { display: flex; justify-content: space-between; padding: 2px 0; }
.lg-match .lg-w { color: #3fb950; font-weight: 700; }
.lg-sched { font-size: 13px; color: #c9d1d9; }
.lg-sched div { padding: 2px 0; }
.lg-trophy { color: #ffd166; font-weight: 700; }
"))

lg_dot <- function(id) span(class = "lg-dot", style = sprintf("background:%s", if (identical(id, LG_YOU)) "#ffd166" else lg_team(id)$color))

lg_standings_ui <- function(lg) {
  st <- lg_standings(lg)
  tags$table(class = "lg-table",
    tags$tr(tags$th("#"), tags$th("Team"), tags$th("W-L"), tags$th("Pts +/-")),
    lapply(seq_len(nrow(st)), function(i) {
      id <- st$id[i]
      cls <- paste(if (id == LG_YOU) "lg-you", if (i == LG_PLAYOFF_TEAMS) "lg-cut")
      tags$tr(class = cls, tags$td(i), tags$td(lg_dot(id), lg_name(id)),
              tags$td(sprintf("%d-%d", st$w[i], st$l[i])),
              tags$td(sprintf("%+d", st$diff[i])))
    }))
}

lg_match_ui <- function(a, b, g, title) {
  row <- function(id, s) div(class = paste("lg-t", if (!is.null(g) && identical(lg_winner(g), id)) "lg-w"),
                             span(lg_dot(id), lg_name(id)), span(if (is.null(s)) "" else s))
  sa <- if (is.null(g)) NULL else if (identical(g$a, a)) g$as else g$bs
  sb <- if (is.null(g)) NULL else if (identical(g$a, b)) g$as else g$bs
  div(class = "lg-match", div(class = "stats", style = "margin:0 0 2px", title), row(a, sa), row(b, sb))
}
lg_find <- function(lg, kind, pair) {
  for (g in lg$res) if (identical(g$kind, kind) && setequal(c(g$a, g$b), pair)) return(g)
  NULL
}
lg_bracket_ui <- function(lg) {
  if (!length(lg$seeds)) return(NULL)
  sd <- function(id) which(lg$seeds == id)
  semis <- lapply(lg$semis, function(s) lg_match_ui(s[1], s[2], lg_find(lg, "semi", s),
                                                     sprintf("Semifinal: %d vs %d", sd(s[1]), sd(s[2]))))
  fin <- if (is.null(lg$final)) div(class = "lg-match", div(class = "stats", style = "margin:0", "The Final"),
                                    div(class = "stats", "Winners meet here. First to 15."))
         else lg_match_ui(lg$final[1], lg$final[2], lg_find(lg, "final", lg$final), "The Final  |  First to 15")
  div(class = "card", style = "border-color:#9d97ea",
      div(class = "who", style = "color:#9d97ea", "Playoffs"),
      div(class = "lg-bracket", semis[[1]], semis[[2]], fin),
      if (!is.null(lg$champ)) div(class = "lg-trophy", style = "margin-top:8px",
                                  sprintf("\U0001F3C6 Season %d champions: %s", lg$season, lg_name(lg$champ))))
}

lg_my_schedule_ui <- function(lg) {
  mine <- list()
  for (w in seq_len(LG_WEEKS)) for (g in lg$weeks[[w]]) if (LG_YOU %in% g) mine[[w]] <- setdiff(g, LG_YOU)
  div(class = "lg-sched", lapply(seq_len(LG_WEEKS), function(w) {
    opp <- mine[[w]]
    g <- NULL
    for (x in lg$res) if (identical(x$kind, "season") && identical(x$week, w) && LG_YOU %in% c(x$a, x$b)) g <- x
    res <- if (is.null(g)) (if (identical(lg$phase, "season") && w == lg$week) "next up" else "")
           else sprintf("%s %d-%d", if (identical(lg_winner(g), LG_YOU)) "W" else "L", g$as, g$bs)
    div(sprintf("Week %d  vs %s  ", w, lg_name(opp)),
        span(style = if (startsWith(res, "W")) "color:#3fb950;font-weight:700" else if (startsWith(res, "L")) "color:#ff6b6b" else "color:#9aa4b2", res))
  }))
}

lg_last_week_ui <- function(lg) {
  w <- if (identical(lg$phase, "season")) lg$week - 1 else LG_WEEKS
  if (w < 1) return(NULL)
  gs <- Filter(function(g) identical(g$kind, "season") && identical(g$week, w), lg$res)
  if (!length(gs)) return(NULL)
  div(class = "card", div(class = "who", sprintf("Week %d scores", w)),
      div(class = "lg-sched", lapply(gs, function(g) div(lg_line(g)))))
}

lg_next_ui <- function(p, lg) {
  g <- lg_next_game(lg)
  if (is.null(g)) return(NULL)
  t <- lg_team(g$opp)
  lvl <- lg_level(p, g$opp, g$kind)
  div(class = "card", style = "border-color:#ffd166",
      div(class = "who", style = "color:#ffd166", sprintf("Next up: %s", g$label)),
      h3(sprintf("vs %s", t$name)),
      div(class = "stats", sprintf("%s plays %s (around Lv %d). %s First to %d.", t$coach, t$kind, lvl, t$blurb, g$target)),
      div(class = "stats", sprintf("You're sending out %s (Lv %d). Swap who's active at any Coach Center first if you like.",
                                   p$name, p$level)),
      actionButton("lg_play", sprintf("Play %s", if (g$kind == "season") tolower(g$label) else if (g$kind == "semi") "the semifinal" else "the Final"),
                   class = "btn-sig"))
}

lg_screen_ui <- function(p, msg = character(0)) {
  if (is.null(p)) return(div(class = "card", "Get a creature from the coach lab first.", actionButton("lg_leave", "Back to the map")))
  lg <- p$league
  if (is.null(lg)) {
    return(tagList(lg_css, div(class = "card", style = "border-color:#9d97ea",
      div(class = "who", style = "color:#9d97ea", "League Office"),
      h3("The Legends League"),
      div(class = "stats", sprintf("Six teams. A %d-week season: you play every team twice, one game a week, first to %d, with your active creature.", LG_WEEKS, LG_TARGET)),
      div(class = "stats", sprintf("The top %d make the playoffs: semifinals, then the Final (first to %d). Win it all for a trophy and %d coins.",
                                   LG_PLAYOFF_TEAMS, LG_FINAL_TARGET, LG_REWARD$title + LG_REWARD$playoff_win)),
      div(class = "stats", "The other teams play their games too, so watch the standings."),
      lapply(names(LG_TEAMS), function(id) div(class = "stats", lg_dot(id), tags$b(LG_TEAMS[[id]]$name), sprintf(" (%s): %s", LG_TEAMS[[id]]$coach, LG_TEAMS[[id]]$blurb))),
      actionButton("lg_join", "Sign up for Season 1", class = "btn-sig"),
      actionButton("lg_leave", "Back to the map", class = "btn-quiet"))))
  }
  status <- switch(lg$phase,
    season   = sprintf("Week %d of %d", lg$week, LG_WEEKS),
    playoffs = if (isTRUE(lg$out)) "Playoffs (you're out)" else if (is.null(lg$final)) "Playoffs: semifinals" else "Playoffs: the Final",
    done     = sprintf("Season over. Champions: %s", lg_name(lg$champ)))
  r <- lg_record(lg)
  tagList(lg_css,
    div(class = "card", style = "border-color:#9d97ea",
        div(class = "who", style = "color:#9d97ea", sprintf("Legends League  |  Season %d", lg$season)),
        h3(status),
        div(class = "stats", sprintf("Your record: %d-%d (%s)  |  Trophies: %d", r$w, r$l, lg_ord(r$place), lg$titles %||% 0)),
        if (length(msg)) div(class = "summary", lapply(msg, div))),
    lg_next_ui(p, lg),
    if (!identical(lg$phase, "season")) lg_bracket_ui(lg),
    div(class = "card", div(class = "who", "Standings"), lg_standings_ui(lg),
        div(class = "stats", sprintf("Top %d (above the dashed line) make the playoffs.", LG_PLAYOFF_TEAMS))),
    lg_last_week_ui(lg),
    div(class = "card", div(class = "who", "Your schedule"), lg_my_schedule_ui(lg)),
    if (length(lg$history)) div(class = "card", div(class = "who", "Trophy case"),
      div(class = "lg-sched", lapply(rev(lg$history), function(h)
        div(class = if (isTRUE(h$title)) "lg-trophy",
            sprintf("Season %d: %s%d-%d, %s in the standings. Champs: %s", h$season,
                    if (isTRUE(h$title)) "\U0001F3C6 CHAMPIONS, " else "", h$w, h$l, lg_ord(h$place), lg_name(h$champ)))))),
    if (identical(lg$phase, "done")) actionButton("lg_new", sprintf("Start Season %d", lg$season + 1), class = "btn-sig"),
    actionButton("lg_leave", "Back to the map", class = "btn-quiet"))
}

# ---- Server side ------------------------------------------------------
# start_battle and save come from app.R's server
lg_server <- function(input, output, rv, start_battle, save) {
  rv$lg_game <- NULL
  rv$lg_msg  <- character(0)

  output$lg_screen <- renderUI(lg_screen_ui(rv$player, rv$lg_msg))

  observeEvent(input$lg_join, {
    p <- rv$player
    if (is.null(p) || !is.null(p$league)) return()
    p$league <- lg_new_season()
    rv$player <- p; save(p)
    rv$lg_msg <- sprintf("You're in! Season 1 starts with %s vs %s.",
                         lg_next_game(p$league)$label, lg_name(lg_next_game(p$league)$opp))
  })

  observeEvent(input$lg_new, {
    p <- rv$player
    if (is.null(p) || !identical(p$league$phase, "done")) return()
    p$league <- lg_new_season(p$league)
    rv$player <- p; save(p)
    rv$lg_msg <- sprintf("Season %d is on. Everybody's 0-0 again.", p$league$season)
  })

  observeEvent(input$lg_play, {
    p <- rv$player
    g <- lg_next_game(p$league)
    if (is.null(g) || rv$stage != "league") return()
    t <- lg_team(g$opp)
    start_battle(t$coach)
    cpu <- lg_cpu(rv$player, g$opp, g$kind)
    g$tag <- paste0("lg", sample.int(1e9, 1))
    cpu$lg_tag <- g$tag
    rv$cpu <- cpu
    rv$target <- g$target
    rv$lg_game <- g
    rv$lg_msg <- character(0)
    rv$log <- c(persona_line(cpu),
                cc_hook("cc_home_line", rv$player, rv$map),
                sprintf("LEGENDS LEAGUE, %s: %s of the %s sends out %s (Lv %d)! First to %d.",
                        g$label, t$coach, t$name, cpu$name, cpu$level, g$target))
  })

  observeEvent(input$lg_leave, { rv$stage <- "town" })
}

# After a league game, "Back to the league" brings you to the office
lg_back <- function(rv) {
  rv$lg_game <- NULL
  rv$stage <- "league"
}
