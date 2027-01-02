# ============================================================
# Court Legends  -  Online multiplayer test (multiplayer.R)
#
# Run it from the game's folder, in the RStudio Console:
#   source("multiplayer_test.R")
# or in a terminal:  Rscript multiplayer_test.R
#
# Part 1 always runs, with a pretend database inside R: it plays whole online
# games between two made-up players and checks the rules.
# Part 2 runs only when supabase_config.json is filled in: it plays one short
# game against your real Supabase project (it makes one room, code starts
# with the room's own code, and marks it done at the end).
#
# Nothing here touches your save file.
# ============================================================

suppressPackageStartupMessages(library(shiny))
set.seed(2027)
game <- new.env()
suppressMessages(source("app.R", local = game))
if (!isTRUE(game$MP_ON)) stop("multiplayer.R didn't load. Is it in this folder?")

passed <- 0; failed <- 0
check <- function(ok, what) {
  if (isTRUE(ok)) { passed <<- passed + 1; cat("  ok   ", what, "\n") }
  else            { failed <<- failed + 1; cat("  FAIL ", what, "\n") }
}

with(game, {

# Two coaches, each with their own save
make_coach <- function(kind, level) {
  p <- new_creature(kind, level)
  p$coins <- 250; p$xp <- 40; p$wins <- 7
  p
}
q_save   <- make_coach("Blazehoop", 12)
pal_save <- make_coach("Dunkadon", 11)
q_before <- q_save; pal_before <- pal_save

# Play one whole game through the database, the way the two phones would.
# Each "phone" only does what its own game does: reads the room, picks a move
# when it's its turn, and tries to play out the possession.
play_game <- function(db, code, max_turns = 400) {
  sides <- c("host", "guest")
  for (i in seq_len(max_turns)) {
    for (side in sides) {
      r <- mp_fetch(db, code)
      if (identical(r$status, "done")) return(r)
      if (side == "host") r <- mp_start_if_ready(db, r)
      r <- mp_try_resolve(db, r)
      if (identical(r$status, "battle") && is.null(r[[paste0(side, "_move")]])) {
        st <- mp_unpack(r$state)
        mine <- st[[side]]
        opts <- if (identical(st$offense, side)) mp_off_moves(mine) else mp_def_moves(mine)
        mp_submit(db, r, side, sample(opts, 1))
      }
    }
  }
  mp_fetch(db, code)
}

cat("\nPart 1: pretend database\n")

# ---- Config ------------------------------------------------------------------
tmp <- tempfile(fileext = ".json")
check(is.null(mp_config(tmp)), "no config file: online play is off")
writeLines('{"url": "https://YOUR-PROJECT.supabase.co", "key": "YOUR-ANON-KEY"}', tmp)
check(is.null(mp_config(tmp)), "the example file's placeholders count as not set up")
writeLines('{"url": "https://abc.supabase.co/", "key": "sb_publishable_test"}', tmp)
cfg <- mp_config(tmp)
check(identical(cfg$url, "https://abc.supabase.co") && identical(cfg$key, "sb_publishable_test"),
      "a filled-in config is read (and the trailing / is dropped)")

# ---- Room codes --------------------------------------------------------------
codes <- replicate(300, mp_new_code())
check(all(grepl("^[A-HJKMNP-Z2-9]{6}$", codes)), "room codes are 6 characters with no 0, O, 1, I or L")

# ---- Host, join, lobby ---------------------------------------------------------
db <- mp_local_db()
room <- mp_host(db, "phone-q", "Q", mp_snapshot(q_save))
check(is.list(room) && identical(room$status, "waiting"), "Host a game makes a waiting room")
code <- room$code
check(is.character(mp_join(db, "ZZZZZZ", "phone-pal", "Pal", mp_snapshot(pal_save))), "a wrong code is refused")
check(is.character(mp_join(db, code, "phone-q", "Q", mp_snapshot(q_save))), "you can't join your own room")
check(is.character(mp_join(db, "AB1", "phone-pal", "Pal", mp_snapshot(pal_save))), "a short code is refused")
j <- mp_join(db, tolower(paste(substr(code, 1, 3), substr(code, 4, 6))), "phone-pal", "Pal", mp_snapshot(pal_save))
check(is.list(j) && identical(j$status, "lobby"), "Join works with the code (lower case and a space are fine)")
check(is.character(mp_join(db, code, "phone-3", "Third", mp_snapshot(pal_save))), "a third player can't join a full room")
lob <- mp_fetch(db, code)
hc <- mp_unpack(lob$host_creature); gc <- mp_unpack(lob$guest_creature)
check(identical(hc$name, "Blazehoop") && identical(gc$name, "Dunkadon") && hc$level == 12 && gc$level == 11,
      "the lobby has both players' active creatures")
check(is.null(hc$coins) && is.null(hc$bench) && is.null(hc$xp), "coins, bench and XP stay home (not sent online)")
check(identical(mp_start_if_ready(db, lob)$status, "lobby"), "the battle waits until both players are ready")
mp_set_ready(db, code, "host")
check(identical(mp_start_if_ready(db, mp_fetch(db, code))$status, "lobby"), "one player ready isn't enough")
mp_set_ready(db, code, "guest")
b <- mp_start_if_ready(db, mp_fetch(db, code))
st <- mp_unpack(b$state)
check(identical(b$status, "battle") && b$turn == 1 && st$offense %in% c("host", "guest"),
      "both ready: the battle starts and a coin flip gives someone the ball")
check(st$host$points == 0 && st$host$stamina == st$host$max_stamina && !isTRUE(st$host$sig_used),
      "both creatures start at 0 points and full stamina")

# ---- One possession ------------------------------------------------------------
o <- st$offense; d <- mp_other(o)
s1 <- mp_submit(db, b, o, "Three")
check(!is.null(s1) && identical(s1[[paste0(o, "_move")]], "Three"), "the player with the ball locks in a shot")
check(is.null(mp_submit(db, mp_fetch(db, code), o, "Drive")), "a locked-in pick can't be changed")
r1 <- mp_try_resolve(db, mp_fetch(db, code))
check(r1$turn == 1, "nothing plays out until both picks are in")
mp_submit(db, mp_fetch(db, code), d, "Contest")
before <- mp_fetch(db, code)
ra <- mp_try_resolve(db, before)          # the host's game plays it...
rb <- mp_try_resolve(db, before)          # ...and the guest's game tries too, a moment later
check(ra$turn == 2 && rb$turn == 2 && mp_fetch(db, code)$turn == 2, "the possession plays out exactly once, even when both games try")
check(is.null(ra$host_move) && is.null(ra$guest_move), "picks are cleared for the next possession")

# Same rules as single player: the online turn matches resolve_possession with the same dice
seed <- mp_seed(code, 1)
expect <- mp_with_dice(seed, resolve_possession(st[[o]], st[[d]], "Three", "Contest"))
got <- mp_unpack(ra$state)
check(identical(got$log[1], expect$msg) && identical(got[[o]]$points, expect$att$points),
      "the possession is the same as single player's resolve_possession (same dice, same result)")
check(identical(mp_play_turn(st, "Three", "Contest", seed), mp_play_turn(st, "Three", "Contest", seed)),
      "both phones get the same result from the same possession")

# ---- Moves each side may pick ------------------------------------------------
low <- mp_snapshot(new_creature("Swishtail", 1))
check(!("Sig" %in% mp_off_moves(low)), "a Lv 1 creature has no signature move yet")
check("Sig" %in% mp_off_moves(st$host), "a Lv 12 creature can use its signature move")
used <- st$host; used$sig_used <- TRUE
check(!("Sig" %in% mp_off_moves(used)), "the signature move is once per game")
check(all(names(def_moves) %in% mp_def_moves(st$guest)), "the defender gets Contest, Block, Steal and Rest")
t2 <- st; t2$offense <- "host"
t2 <- mp_play_turn(t2, "Sig", "Contest", 99)
check(isTRUE(t2$host$sig_used), "using the signature move marks it used")

# ---- Whole games ----------------------------------------------------------------
results <- character(0); scores_ok <- TRUE; ends_ok <- TRUE
for (g in 1:20) {
  gdb <- mp_local_db()
  h <- mp_host(gdb, "phone-q", "Q", mp_snapshot(q_save))
  mp_join(gdb, h$code, "phone-pal", "Pal", mp_snapshot(pal_save))
  mp_set_ready(gdb, h$code, "host"); mp_set_ready(gdb, h$code, "guest")
  fin <- play_game(gdb, h$code)
  fs <- mp_unpack(fin$state)
  results <- c(results, fin$winner %||% "none")
  if (!identical(fin$status, "done") || !identical(fin$end_reason, "score")) ends_ok <- FALSE
  w <- fin$winner; l <- mp_other(w)
  if (is.null(w) || fs[[w]]$points < 11 || fs[[l]]$points >= 11) scores_ok <- FALSE
}
check(ends_ok, "20 whole games all finish by score")
check(scores_ok, "the winner always has 11 or more and the loser less than 11")
cat(sprintf("         (host won %d, guest won %d)\n", sum(results == "host"), sum(results == "guest")))

# ---- Leaving ---------------------------------------------------------------------
ldb <- mp_local_db()
h <- mp_host(ldb, "phone-q", "Q", mp_snapshot(q_save))
mp_join(ldb, h$code, "phone-pal", "Pal", mp_snapshot(pal_save))
mp_set_ready(ldb, h$code, "host"); mp_set_ready(ldb, h$code, "guest")
r <- mp_start_if_ready(ldb, mp_fetch(ldb, h$code))
mp_beat(ldb, h$code, "host")
ldb$patch(MP_TABLE, mp_q(code = paste0("eq.", h$code)), list(guest_seen = mp_now_txt(Sys.time() - 59)))
r <- mp_check_left(ldb, mp_fetch(ldb, h$code), "host")
check(identical(r$status, "battle"), "59 quiet seconds: the game goes on")
ldb$patch(MP_TABLE, mp_q(code = paste0("eq.", h$code)), list(guest_seen = mp_now_txt(Sys.time() - 61)))
r <- mp_check_left(ldb, mp_fetch(ldb, h$code), "host")
check(identical(r$status, "done") && identical(r$winner, "host") && identical(r$end_reason, "left"),
      "61 quiet seconds: the player who stayed wins")

fdb <- mp_local_db()
h <- mp_host(fdb, "phone-q", "Q", mp_snapshot(q_save))
mp_join(fdb, h$code, "phone-pal", "Pal", mp_snapshot(pal_save))
r <- mp_leave(fdb, mp_fetch(fdb, h$code), "guest")
check(identical(r$winner, "host") && identical(r$end_reason, "forfeit"), "Leave game: the other player wins right away")

cdb <- mp_local_db()
h <- mp_host(cdb, "phone-q", "Q", mp_snapshot(q_save))
r <- mp_leave(cdb, mp_fetch(cdb, h$code), "host")
check(identical(r$status, "done") && is.null(r$winner), "closing a room nobody joined just closes it")
h <- mp_host(cdb, "phone-q", "Q", mp_snapshot(q_save))
cdb$patch(MP_TABLE, mp_q(code = paste0("eq.", h$code)), list(host_seen = mp_now_txt(Sys.time() - 120)))
check(is.character(mp_join(cdb, h$code, "phone-pal", "Pal", mp_snapshot(pal_save))), "an old room whose host left can't be joined")

# ---- No XP, coins or practice ----------------------------------------------------
check(identical(q_save, q_before) && identical(pal_save, pal_before), "online games never change either player's save")

# ---- The screens (a quick run of the real Shiny code) ------------------------------
old_opt <- options(cl_mp_local = TRUE); .mp_env$local <- NULL
# testServer() wants a module, so wrap mp_server() in one for the test
mp_test_module <- function(id, rv) moduleServer(id, function(input, output, session) {
  mp <- mp_server(input, output, rv, session)
})
rv_q <- reactiveValues(stage = "hub", player = q_save)
host_code <- NULL
testServer(mp_test_module, args = list(rv = rv_q), {
  session$setInputs(mp_open = 1)
  check(identical(rv$stage, "online"), "Play online opens the online screen")
  session$setInputs(mp_name = "Q", mp_host = 1)
  host_code <<- mp$code
  check(!is.null(mp$code) && grepl(mp$code, output$mp_body$html, fixed = TRUE), "the room code shows on the host's screen")
})
rv_p <- reactiveValues(stage = "hub", player = pal_save)
testServer(mp_test_module, args = list(rv = rv_p), {
  session$setInputs(mp_open = 1, mp_name = "Pal", mp_code = host_code, mp_join = 1)
  check(identical(mp$row$status, "lobby") && grepl("Blazehoop", output$mp_body$html), "the guest's lobby shows the host's creature")
  session$setInputs(mp_ready = 1)
  mp_set_ready(.mp_env$local, host_code, "host")
  mp_start_if_ready(.mp_env$local, mp_fetch(.mp_env$local, host_code))
  session$elapse(1600)
  check(identical(mp$row$status, "battle") && grepl("First to 11", output$mp_body$html), "after both are ready, the guest's poll picks up the battle")
  st <- mp_unpack(mp$row$state)
  btn <- if (identical(st$offense, "guest")) mp_btn_id("off", "Jumper") else mp_btn_id("def", "Contest")
  do.call(session$setInputs, setNames(list(1), btn))
  check(!is.null(mp_fetch(.mp_env$local, host_code)$guest_move), "tapping a move button locks in the guest's pick")
  check(grepl("Locked in", output$mp_body$html), "the guest sees Locked in while waiting")
  session$setInputs(mp_leave = 1)
  check(identical(mp$row$status, "done") && grepl("You lost", output$mp_body$html), "Leave game ends it as a loss for the one who left")
})
options(old_opt); .mp_env$local <- NULL

# ============================================================
cat("\nPart 2: your real Supabase project\n")
cfg <- mp_config()
if (is.null(cfg)) {
  cat("  skipped: supabase_config.json isn't filled in yet\n")
} else {
  live <- mp_supabase_db(cfg)
  res <- tryCatch({
    h <- mp_host(live, "test-host", "Test host", mp_snapshot(q_save))
    if (is.character(h)) stop(h)
    check(identical(h$status, "waiting"), sprintf("made room %s in Supabase", h$code))
    j <- mp_join(live, h$code, "test-guest", "Test guest", mp_snapshot(pal_save))
    if (is.character(j)) stop(j)
    check(identical(j$status, "lobby"), "joined it")
    mp_set_ready(live, h$code, "host"); mp_set_ready(live, h$code, "guest")
    fin <- play_game(live, h$code)
    check(identical(fin$status, "done") && !is.null(fin$winner), sprintf("played a whole game (%s won)", fin$winner %||% "nobody"))
    TRUE
  }, error = function(e) { check(FALSE, paste("Supabase:", conditionMessage(e))); FALSE })
}

})

cat(sprintf("\n%d passed, %d failed\n", passed, failed))
if (failed > 0 && !interactive()) quit(status = 1)
