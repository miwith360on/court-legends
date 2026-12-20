# ============================================================
# Court Legends  -  Highlight mixtape (its own module)
#
# Your best plays of the week, cut into a short reel in the Coach Center that
# you can play back and share with friends.
#
#   What counts (your side only, in 1v1 and 2v2):
#     Game-winner          the shot that wins a game                 4 stars
#     On fire              the three that sets you on fire           4 stars
#     Signature move       a made signature move (Deep Three...)     3 stars
#     And-one              a bucket plus the free throw (and_ones.R) 3 stars
#     Posterized           a made drive or slam right over a Block   2 stars
#     Rejected             you block their shot                      2 stars
#     Pickpocket           you steal it                              1 star
#   The reel:   the week's top 5 plays (most stars first, newest first on a
#               tie). Weeks start on Monday; last week's tape stays one more
#               week, then it's gone.
#   Sharing:    "Copy the tape" copies a short text version of the reel to
#               paste in a message. Nothing is posted anywhere by the game.
#
# Star values and the play names are placeholders.
#
# How it plugs in: this file wraps resolve_possession() from app.R to spot
# plays, and hm_server() files them when a game ends and draws the card.
# Take this file away and the tapes stay in the save, just out of sight.
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "hm"))

HM_STARS <- c(winner = 4, fire = 4, sig = 3, and1 = 3, poster = 2, block = 2, steal = 1)
HM_REEL  <- 5
HM_KEEP  <- 40   # plays kept per week

hm_week <- function(d = Sys.Date()) d - (as.POSIXlt(d)$wday + 6) %% 7   # that week's Monday
hm_week_key <- function(d = Sys.Date()) format(hm_week(d), "%Y-%m-%d")

hm_mine <- function(cr) is.null(cr$persona)   # CPU creatures have a personality; yours don't

# The plays from one possession, for your side
hm_spot <- function(r, att, def, off_move) {
  out <- list()
  add <- function(kind, txt) out[[length(out) + 1]] <<- list(kind = kind, stars = HM_STARS[[kind]], txt = txt)
  if (hm_mine(att) && !hm_mine(def)) {
    me <- att$name; them <- def$name
    if (isTRUE(r$fire)) add("fire", sprintf("%s catches fire with a third straight three on %s", me, them))
    else if (isTRUE(r$made) && identical(off_move, "Sig"))
      add("sig", sprintf("%s hits the %s on %s", me, sig_moves[[kind_of(att)]]$name %||% "signature move", them))
    if (isTRUE(r$and1) && (r$att$points %||% 0) > (att$points %||% 0) + 2)
      add("and1", sprintf("%s scores through contact on %s and hits the free throw", me, them))
    if (isTRUE(r$made) && identical(r$def_move, "Block") &&
        identical(lo_call("lo_like", off_move, off_move), "Drive"))
      add("poster", sprintf("%s finishes right over %s's block", me, them))
  } else if (hm_mine(def) && !hm_mine(att)) {
    me <- def$name; them <- att$name
    if (identical(r$made, FALSE) && identical(r$def_move, "Block")) add("block", sprintf("%s sends %s's shot back", me, them))
    if (isTRUE(r$stolen)) add("steal", sprintf("%s picks %s's pocket", me, them))
  }
  out
}

hm_session <- function() shiny::getDefaultReactiveDomain()

hm_note <- function(r, att, def, off_move) {
  s <- hm_session()
  if (is.null(s) || is.null(s$userData$hm_game)) return(invisible())
  g <- s$userData$hm_game
  plays <- hm_spot(r, att, def, off_move)
  if (length(plays)) g$plays <- c(g$plays, plays)
  if (hm_mine(att) && isTRUE(r$made)) g$last <- sprintf("%s's %s", att$name,
                                                       if (identical(off_move, "Sig")) sig_moves[[kind_of(att)]]$name %||% "shot" else tolower(off_move))
  s$userData$hm_game <- g
  invisible()
}

if (!isTRUE(attr(resolve_possession, "hm_wrapped"))) {
  hm_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- hm_base_possession(att, def, off_move, def_move)
    tryCatch(hm_note(r, att, def, off_move), error = function(e) NULL)
    r
  }
  attr(resolve_possession, "hm_wrapped") <- TRUE
}

# File a finished game's plays into the save
hm_file <- function(p, plays, vs, score) {
  wk <- hm_week_key()
  tape <- p$hm %||% list()
  keep <- c(wk, hm_week_key(hm_week() - 7))
  tape <- tape[names(tape) %in% keep]
  day <- format(Sys.Date(), "%a %b %d")
  new <- lapply(plays, function(x) c(x, list(vs = vs, score = score, day = day, t = as.numeric(Sys.time()))))
  tape[[wk]] <- tail(c(tape[[wk]] %||% list(), new), HM_KEEP)
  p$hm <- tape
  p
}

hm_reel <- function(p, wk = hm_week_key()) {
  plays <- (p$hm %||% list())[[wk]] %||% list()
  if (!length(plays)) return(list())
  o <- order(-vapply(plays, function(x) as.numeric(x$stars), 0), -vapply(plays, function(x) as.numeric(x$t %||% 0), 0))
  plays[head(o, HM_REEL)]
}

hm_text <- function(p, reel) {
  head <- sprintf("Court Legends mixtape, week of %s (%s):", format(hm_week(), "%b %d"), p$name)
  paste(c(head, vapply(seq_along(reel), function(i) {
    x <- reel[[i]]
    sprintf("%d. %s (%s, %s) %s", i, x$txt, x$day, x$score, strrep("*", x$stars))
  }, "")), collapse = "\n")
}

HM_CSS <- "
.hm-reel { position: relative; height: 64px; overflow: hidden; border-radius: 8px; background: #14161c; margin: 8px 0; }
.hm-clip { position: absolute; inset: 0; display: flex; align-items: center; justify-content: center; padding: 6px 10px;
           text-align: center; color: #ffd166; font-weight: 700; opacity: 0; }
.hm-play .hm-clip { animation: hm-show 3s ease-in-out both; }
@keyframes hm-show { 0% { opacity: 0; transform: scale(0.96); } 15%, 85% { opacity: 1; transform: scale(1); } 100% { opacity: 0; } }
@media (prefers-reduced-motion: reduce) { .hm-play .hm-clip { animation: none; } .hm-clip:first-child { opacity: 1; } }
"
HM_JS <- "
function hmPlay() { var r = document.getElementById('hm-reel'); if (!r) return; r.classList.remove('hm-play'); void r.offsetWidth; r.classList.add('hm-play'); }
function hmCopy() { var t = document.getElementById('hm-text'); if (!t) return; t.select();
  if (navigator.clipboard) navigator.clipboard.writeText(t.value); else document.execCommand('copy');
  var b = document.getElementById('hm-copy'); if (b) b.textContent = 'Copied'; }
"

hm_card <- function(p) {
  reel <- hm_reel(p)
  div(class = "card", style = "border-color:#d4537e",
      tags$style(HTML(HM_CSS)), tags$script(HTML(HM_JS)),
      div(class = "who", style = "color:#d4537e", sprintf("Highlight mixtape  |  Week of %s", format(hm_week(), "%b %d"))),
      if (!length(reel)) div(class = "stats", "No highlights yet this week. Game-winners, signature moves, and-ones, blocks and steals all make the tape.")
      else tagList(
        div(id = "hm-reel", class = "hm-reel",
            lapply(seq_along(reel), function(i) div(class = "hm-clip", style = sprintf("animation-delay:%ds", 3 * (i - 1)),
                                                    sprintf("%s  %s", strrep("\u2605", reel[[i]]$stars), reel[[i]]$txt)))),
        lapply(seq_along(reel), function(i) div(class = "stats",
          sprintf("%d. %s  (%s, %s)", i, reel[[i]]$txt, reel[[i]]$day, reel[[i]]$score))),
        tags$button(class = "btn btn-sig", "Play the tape", onclick = "hmPlay()"),
        tags$button(id = "hm-copy", class = "btn btn-quiet", "Copy the tape", onclick = "hmCopy()"),
        tags$textarea(id = "hm-text", readonly = "readonly", rows = 3,
                      style = "width:100%; margin-top:6px; font-size:12px; background:#14161c; color:#e6e6e6; border:1px solid #2e2e33; border-radius:6px",
                      hm_text(p, reel))))
}

hm_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  output$hm_card <- renderUI({ req(rv$player); hm_card(rv$player) })

  observeEvent(rv$stage, {
    if (is.null(session)) return()
    if (rv$stage %in% c("battle", "duo")) session$userData$hm_game <- list(plays = list(), last = NULL)
    else session$userData$hm_game <- NULL
  })

  observeEvent(rv$winner, {
    p <- rv$player
    if (is.null(p) || is.null(rv$winner) || is.null(session)) return()
    g <- session$userData$hm_game
    if (is.null(g)) return()
    session$userData$hm_game <- NULL
    duo <- identical(rv$stage, "duo")
    vs <- rv$opponent %||% if (duo) "a pickup duo" else sprintf("a wild %s", rv$cpu$name %||% "creature")
    score <- if (duo) {
      sprintf("%d-%d", sum(vapply(rv$team, function(x) x$points %||% 0, 0)), sum(vapply(rv$cpus, function(x) x$points %||% 0, 0)))
    } else sprintf("%d-%d", p$points %||% 0, rv$cpu$points %||% 0)
    plays <- g$plays
    if (identical(rv$winner, "player") && !is.null(g$last))
      plays <- c(plays, list(list(kind = "winner", stars = HM_STARS[["winner"]], txt = sprintf("Game-winner: %s beats %s", g$last, vs))))
    if (!length(plays)) return()
    rv$player <- hm_file(p, plays, vs, score)
    save_game(rv$player)
  })
}
