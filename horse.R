# ============================================================
# Court Legends  -  HORSE challenges (its own module)
#
# Some trainers would rather play HORSE than a full game.
#
#   Who asks:
#     - Swish Sam and Range Rita (Blacktop Gym), once you've beaten them in
#       a game. Talk to them again and they ask for HORSE.
#     - Gym Leader Splash, once you hold the Shooting Badge.
#     - Wanderin' Wren, the roaming shooter. Wren always asks for HORSE
#       instead of a game.
#
#   How it plays (turn by turn, like a battle):
#     - A coin flip says who calls the first shot.
#     - The caller picks a trick shot and takes it. Miss, and the other side
#       calls next. Make it, and the other side has to match it. Miss the
#       match and you take a letter. The caller keeps calling until they
#       miss.
#     - You can't call the same shot two times in a row.
#     - Your tap takes your shot, and the other side's answer plays out on
#       the same tap, like a possession in a battle.
#     - Spell H-O-R-S-E and you lose.
#
#   The shots (the first three are from Q's plan, the last two are picks):
#     Bank shot              off the glass         shooting   base 60%
#     No-look                look away, let it go  shooting and speed   base 45%
#     Behind the backboard   over the top          shooting   base 28%
#     Corner three           deep in the corner    shooting   base 42%
#     Reverse layup          under and around      speed      base 58%
#     Chance = base + (stat - 70) / 200, inside the game's usual limits
#     (5% to 95%, the same clamp() every battle shot uses). No stat cap.
#
#   Same rules for both sides. The CPU calls shots with the same odds you
#   see on the buttons, can't repeat a shot either, and misses on the same
#   dice. It leans toward shots it makes and you don't.
#
#   Win: the trainer hands over one rare item from the Gear shop's rare
#   list (Extra stamina, Move scroll, Lucky headband, Hot hand charm or
#   Scouting report), one your active creature can still take. It's free
#   and doesn't use up the Gear shop's rare item for the day. One prize per
#   trainer per day (the day turns at 8 AM, like the Gear shop). Play again
#   any time for fun. Lose and you lose nothing.
#
# How it plugs in: two hook lines in app.R. talk_trainer() asks hs_offer()
# before a beaten trainer's usual line, and the yes button reads "Let's play
# HORSE". hs_server() opens the game in a pop-up window. This file also
# wraps rt_challenge() from roaming_trainers.R (Wren) and adds "hs" to the
# coach's saved fields. Take this file away and the trainers go back to
# their usual lines (the HORSE record stays in the save).
#
# Needs: nothing else. daily_rare_item.R gives the prize; without it the
# winner gets coins instead. roaming_trainers.R brings Wren.
# ============================================================

# ---- Picks (placeholder names and numbers, change any of them) ------------
HS_WORD     <- c("H", "O", "R", "S", "E")
HS_SHOTS <- list(
  bank    = list(name = "Bank shot",            stat = "shooting",            base = 0.60,
                 call = "off the glass from the wing"),
  nolook  = list(name = "No-look",              stat = c("shooting", "speed"), base = 0.45,
                 call = "eyes on the crowd, ball at the rim"),
  btb     = list(name = "Behind the backboard", stat = "shooting",            base = 0.28,
                 call = "from behind the backboard, up and over"),
  corner  = list(name = "Corner three",         stat = "shooting",            base = 0.42,
                 call = "deep in the corner, toes on the line"),
  reverse = list(name = "Reverse layup",        stat = "speed",               base = 0.58,
                 call = "under the rim and up the other side")
)
HS_MID      <- 70      # the stat that gives the base chance
HS_SCALE    <- 200     # every 2 points of stat over HS_MID is +1%
HS_CPU_EDGE <- 3       # how hard the CPU leans toward its best shot (higher = pickier)
HS_COINS    <- 150     # the prize when daily_rare_item.R isn't loaded

# Trainers who ask for HORSE once they've lost a game to you
HS_TRAINERS <- list(
  "5" = list(ask   = "Swish Sam: You beat me in a game. Bet you can't beat me in HORSE. Win and I've got something rare for you.",
             win   = "Swish Sam: H-O-R-S-E. Spelled it myself. Here, you earned this.",
             lose  = "Swish Sam: That's HORSE! Come back when you can make it off the glass."),
  "6" = list(ask   = "Range Rita: Games are one thing. HORSE is a shooter's test. You call it, I'll make it. Win and I'll give you something rare.",
             win   = "Range Rita: You out-shot a shooter. Take this, it's rare.",
             lose  = "Range Rita: Too much range again! Run it back any time."),
  "X" = list(ask   = "Splash: You took my badge, but HORSE is my game. One round? Beat me and I've got something you can't buy every day.",
             win   = "Splash: ...Nobody beats me in HORSE. Fine. Take this.",
             lose  = "Splash: Splash! HORSE is still mine. Come back any time.",
             badge = "Shooting Badge")
)
# Roaming trainers who always ask for HORSE instead of a game (roaming_trainers.R)
HS_ROAMERS <- list(
  r2 = list(ask  = "Forget a full game. Let's play HORSE. You call it, I match it.",
            win  = "You got me. Here, I found this on the road, it's rare.",
            lose = "That's HORSE! I'll be out on the road if you want another.")
)

COACH_FIELDS <- unique(c(COACH_FIELDS, "hs"))   # the HORSE record and prize days stay with the coach

# ---- The rules ---------------------------------------------------------------
hs_stat <- function(cr, shot) {
  st <- HS_SHOTS[[shot]]$stat
  mean(vapply(st, function(s) as.numeric(cr[[s]] %||% 50), 0))
}
hs_chance <- function(cr, shot) clamp(HS_SHOTS[[shot]]$base + (hs_stat(cr, shot) - HS_MID) / HS_SCALE)
hs_pct <- function(x) sprintf("%d%%", as.integer(round(100 * x)))

# The shots a side may call right now (not the one it called last)
hs_allowed <- function(g, who) setdiff(names(HS_SHOTS), g$last[[who]])

hs_other <- function(who) if (who == "me") "cpu" else "me"
hs_name <- function(g, who) if (who == "me") g$me$name else g$cpu$name
hs_letters <- function(n) if (n == 0) "no letters" else paste(HS_WORD[seq_len(n)], collapse = "-")

# A new game. first = "me" or "cpu" (the coin flip)
hs_new <- function(me, cpu, id, trainer, first = if (stats::runif(1) < 0.5) "me" else "cpu") {
  g <- list(me = me, cpu = cpu, id = id, trainer = trainer,
            letters = list(me = 0, cpu = 0), lead = first, phase = "call",
            shot = NULL, last = list(me = NULL, cpu = NULL), shots = 0,
            log = character(0), over = FALSE, winner = NULL)
  g$log <- c(sprintf("%s wants a game of HORSE! %s (Lv %d) against %s (Lv %d).",
                     trainer, cpu$name, cpu$level %||% 1, me$name, me$level %||% 1),
             sprintf("Coin flip: %s calls the first shot.", if (first == "me") me$name else cpu$name))
  g
}

# The caller takes the shot it called. roll is the dice (0 to 1).
hs_take_call <- function(g, who, shot, roll = stats::runif(1)) {
  stopifnot(!g$over, g$phase == "call", identical(g$lead, who), shot %in% hs_allowed(g, who))
  s <- HS_SHOTS[[shot]]
  cr <- g[[who]]
  g$last[[who]] <- shot
  g$shots <- g$shots + 1
  made <- roll < hs_chance(cr, shot)
  line <- sprintf("%s calls %s, %s...", hs_name(g, who), toupper(s$name), s$call)
  if (made) {
    g$shot <- shot
    g$phase <- "match"
    g$log <- c(g$log, paste(line, "It's good!"),
               sprintf("%s has to match it.", hs_name(g, hs_other(who))))
  } else {
    g$shot <- NULL
    g$lead <- hs_other(who)
    g$log <- c(g$log, paste(line, "No good."),
               sprintf("%s calls the next shot.", hs_name(g, g$lead)))
  }
  g
}

# The other side tries to match. A miss is a letter.
hs_take_match <- function(g, who, roll = stats::runif(1)) {
  stopifnot(!g$over, g$phase == "match", !identical(g$lead, who), !is.null(g$shot))
  s <- HS_SHOTS[[g$shot]]
  g$shots <- g$shots + 1
  made <- roll < hs_chance(g[[who]], g$shot)
  if (made) {
    g$log <- c(g$log, sprintf("%s tries the %s... Matched!", hs_name(g, who), s$name))
  } else {
    g$letters[[who]] <- g$letters[[who]] + 1
    g$log <- c(g$log, sprintf("%s tries the %s... Off the rim. That's %s.", hs_name(g, who), s$name,
                              hs_letters(g$letters[[who]])))
    if (g$letters[[who]] >= length(HS_WORD)) {
      g$over <- TRUE
      g$winner <- hs_other(who)
      g$log <- c(g$log, sprintf("H-O-R-S-E! %s wins.", hs_name(g, g$winner)))
    }
  }
  g$shot <- NULL
  g$phase <- "call"
  g
}

# The CPU's call: it sees the same odds you do, and leans toward a shot it
# makes and you don't. Same list of shots, same no-repeat rule.
hs_cpu_pick <- function(g, who = "cpu") {
  ok <- hs_allowed(g, who)
  them <- hs_other(who)
  w <- vapply(ok, function(k) hs_chance(g[[who]], k) * (1 - hs_chance(g[[them]], k)), 0)
  w <- pmax(w, 1e-6)^HS_CPU_EDGE
  ok[[sample.int(length(ok), 1, prob = w)]]
}

# Whose turn it is: list(who, what), what = "call" or "match"
hs_turn <- function(g) {
  if (g$over) return(NULL)
  if (g$phase == "call") list(who = g$lead, what = "call") else list(who = hs_other(g$lead), what = "match")
}

# One step for the CPU
hs_cpu_step <- function(g) {
  t <- hs_turn(g)
  if (is.null(t) || t$who != "cpu") return(g)
  if (t$what == "call") hs_take_call(g, "cpu", hs_cpu_pick(g, "cpu")) else hs_take_match(g, "cpu")
}
# The CPU plays its turns right away, until it's your shot again (like a
# battle, where their side of the possession plays out on the same tap)
hs_cpu_run <- function(g) {
  n <- 0
  while (!g$over && hs_turn(g)$who == "cpu" && n < 50) { g <- hs_cpu_step(g); n <- n + 1 }
  g
}

# ---- Who asks, and the prize ----------------------------------------------
hs_day <- function(rv) {
  if (exists("dr_day", mode = "function")) return(tryCatch(dr_day(rv), error = function(e) format(Sys.Date())))
  format(Sys.Date())
}
hs_prize_ready <- function(p, id, rv) !identical(p$hs$day[[id]], hs_day(rv))

hs_items_open <- function(p) {
  if (!isTRUE(get0("DR_ON", ifnotfound = FALSE)) || !exists("dr_buy", mode = "function")) return(character(0))
  pool <- dr_pool()
  ok <- vapply(pool, function(k) switch(k,
    headband = !isTRUE(p$dr_headband),
    charm    = !isTRUE(p$hot_hand),
    scout    = !isTRUE(p$dr_scout),
    scroll   = length(lo_call("lo_learnable", character(0), p)) > 0,
    TRUE), TRUE)
  pool[ok]
}

# The prize: a rare item the active creature can still take, free, and it
# doesn't use up the Gear shop's rare item for the day. Returns list(p, msg).
hs_prize <- function(p, rv) {
  open <- hs_items_open(p)
  if (!length(open)) {
    p$coins <- (p$coins %||% 0) + HS_COINS
    return(list(p = p, msg = sprintf("+%d coins.", HS_COINS)))
  }
  k <- open[[sample.int(length(open), 1)]]
  keep <- p$dr_day
  p$coins <- (p$coins %||% 0) + DR_ITEMS[[k]]$price   # dr_buy takes the price back off
  r <- dr_buy(p, k, rv)
  r$p$dr_day <- keep                                  # the shop's daily buy is still there
  list(p = r$p, msg = sprintf("Rare item: %s! %s", DR_ITEMS[[k]]$name, r$msg))
}

# A beaten trainer from HS_TRAINERS asks for HORSE. TRUE if they did.
hs_offer <- function(rv, t, say) {
  h <- HS_TRAINERS[[t]]
  p <- rv$player
  if (is.null(h) || is.null(p) || is.null(TRAINERS[[t]])) return(FALSE)
  if (!is.null(h$badge) && !(h$badge %in% p$badges)) return(FALSE)
  rv$hs_pending <- list(id = t, roam = FALSE)
  say(paste(h$ask, if (!hs_prize_ready(p, t, rv)) "(You already got today's prize from them. This one's for fun.)"), "horse")
  TRUE
}

# Wren asks for HORSE instead of a game (roaming_trainers.R)
if (exists("rt_challenge", mode = "function") && !isTRUE(attr(rt_challenge, "hs_wrapped"))) {
  hs_base_rt_challenge <- rt_challenge
  rt_challenge <- function(rv, id, say) {
    h <- HS_ROAMERS[[id]]
    if (is.null(h) || is.null(RT_CREW[[id]])) return(hs_base_rt_challenge(rv, id, say))
    m <- RT_CREW[[id]]; cr <- rt_world(rv$player)$crew[[id]]
    cpu <- rt_creature(id, cr)
    rv$hs_pending <- list(id = id, roam = TRUE)
    say(sprintf("%s: %s %s My %s is Lv %d.%s", m$name, m$hi, h$ask, cpu$name, cr$level,
                if (!hs_prize_ready(rv$player, id, rv)) " (You already got today's prize from me.)" else ""), "horse")
  }
  attr(rt_challenge, "hs_wrapped") <- TRUE
}

# The trainer's creature: built the same way as for a game
hs_cpu_for <- function(rv, pend) {
  p <- rv$player
  if (isTRUE(pend$roam)) return(rt_creature_now(rv, pend$id))
  tr <- TRAINERS[[pend$id]]
  make_cpu(p$level + (tr$bonus %||% 1), kind = tr$kind, style = tr$style,
           boost = tr$boost %||% 0, boost_stat = tr$boost_stat %||% "shooting")
}
hs_trainer_name <- function(pend) if (isTRUE(pend$roam)) RT_CREW[[pend$id]]$name else TRAINERS[[pend$id]]$name
hs_lines_for <- function(pend) if (isTRUE(pend$roam)) HS_ROAMERS[[pend$id]] else HS_TRAINERS[[pend$id]]

# After the last letter: record, prize, and Wren's world news. Returns list(p, lines)
hs_finish <- function(rv, p, g, pend) {
  won <- identical(g$winner, "me")
  id <- pend$id
  h <- hs_lines_for(pend)
  who <- hs_trainer_name(pend)
  hs <- p$hs %||% list()
  rec <- hs$rec[[id]] %||% list(w = 0, l = 0)
  if (won) rec$w <- rec$w + 1 else rec$l <- rec$l + 1
  hs$rec[[id]] <- rec
  if (won) hs$wins <- (hs$wins %||% 0) + 1 else hs$losses <- (hs$losses %||% 0) + 1
  lines <- if (won) h$win else h$lose
  if (isTRUE(pend$roam)) lines <- sprintf("%s: %s", who, lines)
  if (won) {
    if (hs_prize_ready(p, id, rv)) {
      hs$day[[id]] <- hs_day(rv)
      p$hs <- hs
      pr <- hs_prize(p, rv)
      p <- pr$p
      lines <- c(lines, pr$msg)
    } else {
      p$hs <- hs
      lines <- c(lines, "You already got today's prize from them. Bragging rights only.")
    }
  } else p$hs <- hs
  lines <- c(lines, sprintf("HORSE against %s: you're %d-%d.", who, rec$w, rec$l))
  if (isTRUE(pend$roam) && exists("rt_world", mode = "function")) {
    w <- rt_world(p)
    if (!is.null(w$crew[[id]])) {
      w$crew[[id]]$last_vs <- rt_now()   # same cool-down as after a game
      w$news <- utils::tail(c(w$news, sprintf("%s %s %s in HORSE.", p$name, if (won) "beat" else "lost to", who)),
                            get0("RT_NEWS_MAX", ifnotfound = 12))
      p$world <- w
    }
  }
  list(p = p, lines = lines)
}

# ---- The pop-up --------------------------------------------------------------
HS_CSS <- "
.hs-word { display: flex; gap: 6px; align-items: center; margin: 4px 0; }
.hs-word .who { min-width: 120px; font-weight: 600; }
.hs-let { width: 26px; height: 26px; border-radius: 6px; text-align: center; line-height: 26px; font-weight: 700;
          background: #2e2e33; color: #5b5b66; }
.hs-let.on { background: #e5484d; color: #ffffff; }
.hs-shot { display: block; width: 100%; text-align: left; margin: 4px 0; }
.hs-shot .odds { float: right; opacity: 0.85; }
"

hs_word_row <- function(label, n) {
  div(class = "hs-word", span(class = "who", label),
      lapply(seq_along(HS_WORD), function(i) span(class = if (i <= n) "hs-let on" else "hs-let", HS_WORD[[i]])))
}

hs_btn <- function(label, input_id, value = "1", class = "btn btn-sig") {
  tags$button(class = class, label,
              onclick = sprintf("Shiny.setInputValue('%s', {v: '%s', n: Math.random()}, {priority:'event'})", input_id, value))
}

hs_body_ui <- function(g, done_lines) {
  t <- hs_turn(g)
  act <- if (g$over) {
    div(class = "summary", lapply(done_lines, div))
  } else if (t$who == "me" && t$what == "call") {
    tagList(div(class = "stats", "Your call. Pick a shot (you  |  them):"),
            lapply(names(HS_SHOTS), function(k) {
              b <- tags$button(class = "btn hs-shot", HS_SHOTS[[k]]$name,
                               span(class = "odds", sprintf("%s  |  %s", hs_pct(hs_chance(g$me, k)), hs_pct(hs_chance(g$cpu, k)))),
                               onclick = sprintf("Shiny.setInputValue('hs_call', {v: '%s', n: Math.random()}, {priority:'event'})", k))
              if (!(k %in% hs_allowed(g, "me"))) { b$attribs$disabled <- "disabled"; b$attribs$title <- "You just called this one" }
              b
            }))
  } else if (t$who == "me") {
    tagList(div(class = "stats", sprintf("Match the %s (%s for you).", HS_SHOTS[[g$shot]]$name, hs_pct(hs_chance(g$me, g$shot)))),
            hs_btn("Shoot it", "hs_match"))
  } else hs_btn("Next", "hs_next")   # only if the CPU's turn didn't play out
  tagList(
    tags$style(HTML(HS_CSS)),
    hs_word_row(g$me$name, g$letters$me),
    hs_word_row(sprintf("%s (%s)", g$cpu$name, g$trainer), g$letters$cpu),
    div(class = "summary", lapply(rev(utils::tail(g$log, 9)), div)),
    act)
}

hs_server <- function(input, output, rv) {
  output$hs_body <- renderUI({
    g <- rv$hs_game
    req(g)
    hs_body_ui(g, rv$hs_done %||% character(0))
  })

  hs_open <- function(pend) {
    p <- rv$player
    if (is.null(p) || is.null(pend)) return()
    cpu <- hs_cpu_for(rv, pend)
    g <- hs_new(p, cpu, pend$id, hs_trainer_name(pend))
    if (isTRUE(pend$roam) && isTRUE(tryCatch(rt_raining(rv), error = function(e) FALSE)))
      g$log <- c(g$log[1], "Rain's coming down, so you take it inside to the nearest gym.", g$log[-1])
    rv$hs_now <- pend
    rv$hs_done <- NULL
    rv$hs_game <- hs_cpu_run(g)   # the CPU won the coin flip: it calls first
    showModal(modalDialog(uiOutput("hs_body"), title = "HORSE", easyClose = FALSE, size = "m",
                          footer = modalButton("Close")))
  }

  # Runs before app.R's own yes / not now (priority 10)
  observeEvent(input$choice_yes, {
    if (!identical(rv$dlg_action, "horse")) return()
    pend <- rv$hs_pending
    rv$hs_pending <- NULL
    hs_open(pend)
  }, priority = 10)
  observeEvent(input$choice_no, {
    pend <- rv$hs_pending
    rv$hs_pending <- NULL
    if (isTRUE(pend$roam)) rv$rt_pending <- pend$id   # Wren notices you ducked, like after a game offer
  }, priority = 10)

  hs_after_step <- function(g) {
    g <- hs_cpu_run(g)
    if (g$over && is.null(rv$hs_done)) {
      out <- hs_finish(rv, rv$player, g, rv$hs_now)
      rv$player <- out$p
      rv$hs_done <- out$lines
      save_game(out$p)
    }
    rv$hs_game <- g
  }

  observeEvent(input$hs_call, {
    g <- rv$hs_game
    t <- if (!is.null(g)) hs_turn(g)
    k <- input$hs_call$v
    if (is.null(t) || t$who != "me" || t$what != "call" || !(k %in% hs_allowed(g, "me"))) return()
    hs_after_step(hs_take_call(g, "me", k))
  })
  observeEvent(input$hs_match, {
    g <- rv$hs_game
    t <- if (!is.null(g)) hs_turn(g)
    if (is.null(t) || t$who != "me" || t$what != "match") return()
    hs_after_step(hs_take_match(g, "me"))
  })
  observeEvent(input$hs_next, {
    g <- rv$hs_game
    t <- if (!is.null(g)) hs_turn(g)
    if (is.null(t) || t$who != "cpu") return()
    hs_after_step(g)
  })
}

# Your HORSE record shows on the Coach Center card
if (exists("hub_card", mode = "function") && !isTRUE(attr(hub_card, "hs_wrapped"))) {
  hs_base_hub_card <- hub_card
  hub_card <- function(p) {
    card <- hs_base_hub_card(p)
    w <- p$hs$wins %||% 0; l <- p$hs$losses %||% 0
    if (w + l == 0) return(card)
    tagAppendChild(card, div(class = "stats", sprintf("HORSE: %d-%d", as.integer(w), as.integer(l))))
  }
  attr(hub_card, "hs_wrapped") <- TRUE
}
