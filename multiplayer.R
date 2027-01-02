# ============================================================
# Court Legends  -  Online multiplayer, first version (its own module)
#
# Two players, two phones (or laptops), one live 1v1 battle.
#
#   1. Host a game: you get a 6-character room code to share.
#   2. Join: your friend types the code.
#   3. Lobby: both players see each other's active creature, then tap Ready.
#   4. Battle: Pokemon turn style, same as single player. The player with the
#      ball picks a shot, the other picks a defense. Nobody sees the other's
#      pick. Once both picks are in, the possession plays out with the exact
#      same resolve_possession() rules as single player (and every module that
#      wraps it: and-ones, on fire, the headband, AI grudges...). First to 11.
#
# Shared state: a Supabase project (Postgres plus its REST API). Each game is
# one row in the cl_rooms table (multiplayer_tables.sql makes it). Both
# players' games read the row every 1.5 seconds.
#
# Leaving: each game checks in every few seconds. If a player's game stops
# checking in (closed the tab, lost signal, phone died) for 60 seconds, the
# other player wins. The Leave game button gives up the game right away.
#
# Online games give no XP, coins or practice yet, and they never touch your
# save. Your creature plays exactly as it is in your save.
#
# The Supabase address and key come from supabase_config.json in the game's
# folder (copy supabase_config.example.json and fill it in). That file is in
# .gitignore, so it never goes to GitHub. The key is only read by the R server,
# so it never reaches anyone's browser.
#
# No Supabase handy? Run the game on your laptop with
#   options(cl_mp_local = TRUE)
# before Run App, and open the game in two browser tabs: both tabs share a
# pretend database inside R, so you can host in one tab and join in the other.
#
# How it plugs in (4 lines in app.R): it loads after win_probability.R, the
# Coach Center gets a "Play online (1v1)" button, the screen has an "online"
# stage, and the server calls mp_server(). If this file is missing or breaks,
# the game runs exactly as before with no online button.
# ============================================================

`%||%` <- get0("%||%", ifnotfound = function(a, b) if (is.null(a)) b else a)

MP_TARGET      <- 11     # first to 11, same as a regular battle
MP_POLL_MS     <- 1500   # read the room every 1.5 seconds
MP_BEAT_SECS   <- 5      # check in every 5 seconds
MP_LEFT_SECS   <- 60     # no check-in for 60 seconds = that player left
MP_WARN_SECS   <- 15     # after 15 quiet seconds, show the countdown
MP_LOG_LINES   <- 8      # play-by-play lines shown in the battle
MP_CODE_CHARS  <- strsplit("ABCDEFGHJKMNPQRSTUVWXYZ23456789", "")[[1]]   # no 0/O, 1/I/L
MP_CONFIG_FILE <- "supabase_config.json"
MP_TABLE       <- "cl_rooms"

# ============================================================
# ---- Config --------------------------------------------------
# ============================================================
# supabase_config.json: {"url": "https://xxxx.supabase.co", "key": "anon key"}
# SUPABASE_URL and SUPABASE_ANON_KEY in .Renviron work too.
mp_config <- function(file = MP_CONFIG_FILE) {
  cfg <- NULL
  if (file.exists(file)) {
    cfg <- tryCatch(jsonlite::fromJSON(file, simplifyVector = TRUE), error = function(e) NULL)
  }
  url <- cfg$url %||% Sys.getenv("SUPABASE_URL")
  key <- cfg$key %||% Sys.getenv("SUPABASE_ANON_KEY")
  url <- sub("/+$", "", trimws(as.character(url)[1] %||% ""))
  key <- trimws(as.character(key)[1] %||% "")
  if (!nzchar(url) || !nzchar(key) || grepl("YOUR-PROJECT|YOUR-ANON", paste(url, key))) return(NULL)
  list(url = url, key = key)
}

# ============================================================
# ---- The database --------------------------------------------
# Three calls: get (read rows), insert, patch (update rows that match).
# `query` is PostgREST filters, e.g. "code=eq.ABC123&status=eq.lobby".
# Every call returns a list of rows (each row a named list).
# ============================================================
mp_supabase_db <- function(cfg) {
  call <- function(method, table, query = "", body = NULL) {
    h <- curl::new_handle(timeout = 10)
    # New Supabase keys (sb_publishable_...) go only in the apikey header. The
    # older anon key is a JWT ("eyJ..."), which also goes in Authorization.
    hd <- list("apikey" = cfg$key, "Content-Type" = "application/json", "Prefer" = "return=representation")
    if (startsWith(cfg$key, "eyJ")) hd$Authorization <- paste("Bearer", cfg$key)
    do.call(curl::handle_setheaders, c(list(h), hd))
    curl::handle_setopt(h, customrequest = method)
    if (!is.null(body))
      curl::handle_setopt(h, postfields = as.character(jsonlite::toJSON(body, auto_unbox = TRUE, null = "null", digits = NA)))
    url <- paste0(cfg$url, "/rest/v1/", table, if (nzchar(query)) paste0("?", query) else "")
    r <- curl::curl_fetch_memory(url, handle = h)
    txt <- rawToChar(r$content)
    if (r$status_code >= 300) stop(sprintf("Supabase %d: %s", r$status_code, substr(txt, 1, 200)))
    if (!nzchar(txt)) return(list())
    jsonlite::fromJSON(txt, simplifyVector = FALSE)
  }
  list(
    get    = function(table, query) call("GET", table, query),
    insert = function(table, row) call("POST", table, "", row),
    patch  = function(table, query, fields) call("PATCH", table, query, fields),
    kind   = "supabase")
}

# A pretend database that lives inside R, for trying it out with two browser
# tabs on one laptop (options(cl_mp_local = TRUE)) and for the test script.
# It understands the few filters this file uses: eq, neq, is.null, not.is.null.
mp_local_db <- function() {
  rows <- list()
  match_one <- function(row, f) {
    kv <- strsplit(f, "=", fixed = TRUE)[[1]]
    col <- kv[1]; op <- paste(kv[-1], collapse = "=")
    v <- row[[col]]
    if (op == "is.null")     return(is.null(v))
    if (op == "not.is.null") return(!is.null(v))
    if (startsWith(op, "eq."))  return(!is.null(v) && identical(as.character(v), utils::URLdecode(substring(op, 4))))
    if (startsWith(op, "neq.")) return(is.null(v) || !identical(as.character(v), utils::URLdecode(substring(op, 5))))
    TRUE
  }
  matches <- function(row, query) {
    fs <- strsplit(query, "&", fixed = TRUE)[[1]]
    fs <- fs[nzchar(fs) & !startsWith(fs, "select=")]
    all(vapply(fs, function(f) match_one(row, f), TRUE))
  }
  now_txt <- function() mp_now_txt()
  defaults <- list(status = "waiting", host_ready = FALSE, guest_ready = FALSE, turn = 0L)
  list(
    get = function(table, query) Filter(function(r) matches(r, query), rows),
    insert = function(table, row) {
      if (!is.null(rows[[row$code]])) stop("Supabase 409: duplicate key value violates unique constraint")
      for (k in names(defaults)) if (is.null(row[[k]])) row[[k]] <- defaults[[k]]
      row$created_at <- now_txt(); row$updated_at <- now_txt()
      rows[[row$code]] <<- row
      list(row)
    },
    patch = function(table, query, fields) {
      out <- list()
      for (k in names(rows)) {
        if (!matches(rows[[k]], query)) next
        r <- rows[[k]]
        for (f in names(fields)) r[f] <- list(fields[[f]])   # keeps NULLs as NULL
        r$updated_at <- now_txt()
        rows[[k]] <<- r
        out <- c(out, list(r))
      }
      out
    },
    kind = "local")
}

# Which database this copy of the game uses (NULL = online play is off)
mp_open_db <- function() {
  if (isTRUE(getOption("cl_mp_local"))) {
    if (is.null(.mp_env$local)) .mp_env$local <- mp_local_db()   # shared by every tab
    return(.mp_env$local)
  }
  cfg <- mp_config()
  if (is.null(cfg) || !requireNamespace("curl", quietly = TRUE)) return(NULL)
  mp_supabase_db(cfg)
}
.mp_env <- new.env()

# ============================================================
# ---- Small helpers --------------------------------------------
# ============================================================
mp_now_txt <- function(t = Sys.time()) format(t, tz = "UTC", "%Y-%m-%dT%H:%M:%OS3Z")
mp_parse_time <- function(x) {
  if (is.null(x) || !nzchar(x)) return(NULL)
  x <- sub("(Z|[+-]00:?00)$", "", x)
  as.POSIXct(x, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OS")
}
mp_secs_since <- function(x, now = Sys.time()) {
  t <- mp_parse_time(x)
  if (is.null(t) || is.na(t)) return(Inf)
  as.numeric(difftime(now, t, units = "secs"))
}
mp_other <- function(side) if (identical(side, "host")) "guest" else "host"
mp_pack   <- function(x) as.character(jsonlite::serializeJSON(x, digits = NA))
mp_unpack <- function(x) if (is.null(x) || !nzchar(x)) NULL else tryCatch(jsonlite::unserializeJSON(x), error = function(e) NULL)
mp_q <- function(...) {
  a <- list(...)
  paste(sprintf("%s=%s", names(a), vapply(a, function(v) utils::URLencode(as.character(v), reserved = TRUE), "")), collapse = "&")
}
mp_clean_code <- function(code) toupper(gsub("[^A-Za-z0-9]", "", code %||% ""))
mp_clean_name <- function(name) {
  n <- trimws(gsub("[[:cntrl:]<>]", "", name %||% ""))
  if (!nzchar(n)) "Coach" else substr(n, 1, 20)
}
mp_new_code <- function() paste(sample(MP_CODE_CHARS, 6, replace = TRUE), collapse = "")

# Run expr with its own dice, then put the game's dice back as they were.
# Both players' games roll the same dice for the same possession, so either
# one can play it out and they always agree.
mp_with_dice <- function(seed, expr) {
  had <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  old <- if (had) get(".Random.seed", envir = globalenv(), inherits = FALSE)
  on.exit(if (had) assign(".Random.seed", old, envir = globalenv())
          else if (exists(".Random.seed", envir = globalenv(), inherits = FALSE))
            rm(".Random.seed", envir = globalenv()))
  set.seed(seed)
  expr
}
mp_seed <- function(code, turn) {
  v <- utf8ToInt(paste0(code, ":", turn))
  as.integer(sum(v * seq_along(v) * 131L) %% 2147483000L) + 1L
}

# ============================================================
# ---- Your creature, as it goes online -------------------------
# A copy of your active creature with its real stats (gear and badges
# included), its level, loadout, signature move and specialty. The coach's
# stuff (coins, bench, badges list, world...) stays home.
# ============================================================
mp_snapshot <- function(p) {
  cr <- p
  drop <- c(get0("COACH_FIELDS", ifnotfound = character(0)), "train", "parked", "save_version",
            "xp", "points", "stamina", "sig_used", "rival", "world", "weather")
  for (f in drop) cr[[f]] <- NULL
  cr$species <- kind_of(p)    # keeps the signature move right if the name changes
  cr$points <- 0
  cr$stamina <- cr$max_stamina
  cr$sig_used <- FALSE
  cr <- ds_call("ds_fresh", cr, cr)
  cr
}

# Both players' creatures at tip-off. Same name? The guest's gets "(away)" so
# the play-by-play is easy to follow.
mp_fresh_state <- function(host_cr, guest_cr, first = "host") {
  if (identical(host_cr$name, guest_cr$name)) guest_cr$name <- paste(guest_cr$name, "(away)")
  list(host = host_cr, guest = guest_cr, target = MP_TARGET, offense = first,
       log = character(0), last = NULL)
}

# Moves this creature can pick right now
mp_off_moves <- function(cr) {
  m <- lo_call("lo_off_buttons", setdiff(names(moves), "Rest"), cr)
  m <- setdiff(m, "Sig")
  if (lo_call("lo_carries_sig", TRUE, cr) && sig_ready(cr)) m <- c(m, "Sig")
  c(m, "Rest")
}
mp_def_moves <- function(cr) {
  d <- names(def_moves)
  sp <- ds_call("ds_ready", NULL, cr)
  if (!is.null(sp)) d <- c(d, sp)
  d
}
mp_valid_off <- function(cr, m) m %in% mp_off_moves(cr)
mp_valid_def <- function(cr, d) d %in% mp_def_moves(cr)

# ============================================================
# ---- One possession (pure: no database, no Shiny) -----------
# The same code path as single player: resolve_possession() with whatever
# modules wrap it, then the signature-move flag and the specialty cooldown.
# It plays on a neutral court: no Warehouse lights, no Summit Arena crowd.
# ============================================================
mp_play_turn <- function(state, off_move, def_move, seed) {
  o <- state$offense; d <- mp_other(o)
  att <- state[[o]]; def <- state[[d]]
  if (!mp_valid_off(att, off_move)) off_move <- "Jumper"    # shouldn't happen; never crash
  if (!mp_valid_def(def, def_move)) def_move <- "Contest"
  rp <- get("resolve_possession", mode = "function")
  r <- mp_with_dice(seed, shiny::withReactiveDomain(NULL, rp(att, def, off_move, def_move)))
  att <- r$att
  def <- ds_call("ds_tick", r$def, r$def, !is.null(r$spec))
  if (identical(off_move, "Sig")) att$sig_used <- TRUE
  state[[o]] <- att; state[[d]] <- def
  state$log <- head(c(r$msg, state$log), 40)
  state$last <- list(offense = o, off = off_move, def = def_move, made = r$made, oreb = isTRUE(r$oreb))
  state$winner <- NULL
  if ((att$points %||% 0) >= state$target) state$winner <- o
  else if (!isTRUE(r$oreb)) state$offense <- d
  state
}

# ============================================================
# ---- Room actions (each is a few database calls) ---------------
# Each returns the room row, or a string explaining what went wrong.
# ============================================================
mp_fetch <- function(db, code) {
  rs <- db$get(MP_TABLE, mp_q(code = paste0("eq.", code), select = "*"))
  if (length(rs)) rs[[1]] else NULL
}

mp_host <- function(db, player_id, name, creature) {
  for (try in 1:5) {
    code <- mp_new_code()
    row <- list(code = code, status = "waiting", host_id = player_id, host_name = mp_clean_name(name),
                host_creature = mp_pack(creature), host_seen = mp_now_txt(), turn = 0L)
    res <- tryCatch(db$insert(MP_TABLE, row), error = function(e) conditionMessage(e))
    if (is.list(res) && length(res)) return(res[[1]])
    if (is.character(res) && !grepl("409|duplicate", res)) return(paste("Couldn't make a room:", res))
  }
  "Couldn't make a room. Try again."
}

mp_join <- function(db, code, player_id, name, creature) {
  code <- mp_clean_code(code)
  if (nchar(code) != 6) return("Room codes are 6 letters and numbers.")
  row <- mp_fetch(db, code)
  if (is.null(row)) return(sprintf("No room %s. Check the code with your friend.", code))
  if (identical(row$host_id, player_id)) return("That's your own room. Send the code to a friend.")
  if (!identical(row$status, "waiting") || !is.null(row$guest_id)) return(sprintf("Room %s already has two players.", code))
  if (mp_secs_since(row$host_seen) > MP_LEFT_SECS) return(sprintf("Room %s has closed. Ask your friend for a new code.", code))
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", code), status = "eq.waiting", guest_id = "is.null"),
                  list(guest_id = player_id, guest_name = mp_clean_name(name), guest_creature = mp_pack(creature),
                       guest_seen = mp_now_txt(), status = "lobby"))
  if (!length(res)) return(sprintf("Someone else just joined room %s.", code))
  res[[1]]
}

mp_set_ready <- function(db, code, side) {
  f <- list(TRUE); names(f) <- paste0(side, "_ready")
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", code), status = "eq.lobby"), f)
  if (length(res)) res[[1]] else NULL
}

# The host's game starts the battle once both players are ready
mp_start_if_ready <- function(db, row) {
  if (!identical(row$status, "lobby") || !isTRUE(row$host_ready) || !isTRUE(row$guest_ready)) return(row)
  hc <- mp_unpack(row$host_creature); gc <- mp_unpack(row$guest_creature)
  if (is.null(hc) || is.null(gc)) return(row)
  first <- mp_with_dice(mp_seed(row$code, 0), sample(c("host", "guest"), 1))   # coin flip for the first ball
  st <- mp_fresh_state(hc, gc, first)
  who <- if (first == "host") row$host_name else row$guest_name
  st$log <- c(sprintf("Tip-off! %s wins the coin flip and gets the ball first. First to %d.", who, st$target),
              sprintf("%s's %s (Lv %d) vs %s's %s (Lv %d)!", row$host_name, st$host$name, st$host$level,
                      row$guest_name, st$guest$name, st$guest$level))
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", row$code), status = "eq.lobby"),
                  list(status = "battle", state = mp_pack(st), turn = 1L, offense = first,
                       host_move = NULL, guest_move = NULL))
  if (length(res)) res[[1]] else mp_fetch(db, row$code) %||% row
}

mp_submit <- function(db, row, side, move) {
  f <- list(move); names(f) <- paste0(side, "_move")
  q <- list(code = paste0("eq.", row$code), status = "eq.battle", turn = paste0("eq.", row$turn))
  q[[paste0(side, "_move")]] <- "is.null"
  res <- db$patch(MP_TABLE, do.call(mp_q, q), f)
  if (length(res)) res[[1]] else NULL
}

# Either player's game plays the possession once both picks are in. The
# database only takes the first one (the turn number has to still match), and
# both games would roll the same dice anyway.
mp_try_resolve <- function(db, row) {
  if (!identical(row$status, "battle") || is.null(row$host_move) || is.null(row$guest_move)) return(row)
  st <- mp_unpack(row$state)
  if (is.null(st)) return(row)
  o <- st$offense
  off <- row[[paste0(o, "_move")]]; dfn <- row[[paste0(mp_other(o), "_move")]]
  st2 <- mp_play_turn(st, off, dfn, mp_seed(row$code, row$turn))
  done <- !is.null(st2$winner)
  fields <- list(state = mp_pack(st2), turn = as.integer(row$turn) + 1L, offense = st2$offense,
                 host_move = NULL, guest_move = NULL)
  if (done) { fields$status <- "done"; fields$winner <- st2$winner; fields$end_reason <- "score" }
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", row$code), status = "eq.battle", turn = paste0("eq.", row$turn)), fields)
  if (length(res)) res[[1]] else mp_fetch(db, row$code) %||% row
}

mp_beat <- function(db, code, side) {
  f <- list(mp_now_txt()); names(f) <- paste0(side, "_seen")
  db$patch(MP_TABLE, mp_q(code = paste0("eq.", code), status = "neq.done"), f)
  invisible(TRUE)
}

# How long the other player has been quiet (seconds)
mp_other_quiet <- function(row, side, now = Sys.time()) {
  mp_secs_since(row[[paste0(mp_other(side), "_seen")]], now)
}

# The other player went quiet for 60 seconds: this player wins
mp_check_left <- function(db, row, side, now = Sys.time()) {
  if (!(row$status %in% c("lobby", "battle"))) return(row)
  if (mp_other_quiet(row, side, now) <= MP_LEFT_SECS) return(row)
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", row$code), status = paste0("eq.", row$status)),
                  list(status = "done", winner = side, end_reason = "left"))
  if (length(res)) res[[1]] else mp_fetch(db, row$code) %||% row
}

# Leave game: you give up, the other player wins right away.
# A host alone in the waiting room just closes the room.
mp_leave <- function(db, row, side) {
  if (is.null(row) || identical(row$status, "done")) return(row)
  f <- if (identical(row$status, "waiting")) list(status = "done", end_reason = "cancelled")
       else list(status = "done", winner = mp_other(side), end_reason = "forfeit")
  res <- db$patch(MP_TABLE, mp_q(code = paste0("eq.", row$code), status = "neq.done"), f)
  if (length(res)) res[[1]] else row
}

# ============================================================
# ---- Screens ---------------------------------------------------
# ============================================================
mp_css <- "
.mp-code { font-size: 44px; font-weight: 800; letter-spacing: 8px; color: #ffd166; text-align: center;
           font-family: 'Courier New', monospace; margin: 6px 0 4px 0; }
.mp-wait { color: #9aa4b2; text-align: center; }
.mp-lock { background: #2d333d; border-left: 4px solid #ffd166; padding: 8px 12px; border-radius: 6px; margin: 8px 0; }
.mp-warn { background: #3a2a12; border-left: 4px solid #f28c28; padding: 8px 12px; border-radius: 6px; margin: 8px 0; }
.mp-err  { color: #ff7b72; margin-top: 6px; }
.mp-vs   { text-align: center; font-weight: 800; color: #f28c28; font-size: 20px; margin: 4px 0; }
.mp-prompt { font-weight: 700; margin: 8px 0 4px 0; }
"

mp_ui <- function() {
  tagList(singleton(tags$head(tags$style(HTML(mp_css)))),
          uiOutput("mp_body"),
          uiOutput("mp_status"))
}

mp_button <- function() actionButton("mp_open", "Play online (1v1)", class = "btn-sig")

mp_lobby_card <- function(cr, who, ready) {
  sg <- sig_moves[[kind_of(cr)]]
  mv <- setdiff(mp_off_moves(cr), "Rest")
  mv <- vapply(mv, function(m) if (m == "Sig") sg$name %||% "Signature" else m, "")
  div(class = paste("card", ev_call("evo_card_class", NULL, cr)),
      div(class = "who", who, if (ready) span(style = "color:#3fb950", "  READY")),
      h3(sprintf("%s  Lv %d", cr$name, cr$level), ev_call("evo_badge", NULL, cr)),
      div(class = "stats", sprintf("%s  |  OVR %d", kind_of(cr), ovr(cr))),
      div(class = "stats", sprintf("SHT %d | SPD %d | DEF %d | STA %d", cr$shooting, cr$speed, cr$defense, cr$max_stamina),
          wr_call("wr_stat_text", NULL, cr)),
      div(class = "stats", "Moves: ", paste(mv, collapse = ", ")),
      if (!is.null(sg) && (cr$level %||% 1) < SIG_LEVEL) div(class = "stats", sprintf("Signature %s unlocks at Lv %d", sg$name, SIG_LEVEL)))
}

mp_off_label <- function(cr, m) {
  if (m == "Sig") { s <- sig_moves[[kind_of(cr)]]; return(sprintf("%s (%d pts, -%d stamina, 1x per battle)", s$name, s$pts, s$cost)) }
  if (m %in% names(moves)) return(move_label(m))
  lo_call("lo_label", m, m)
}
mp_def_label <- function(cr, d) {
  if (d %in% names(def_moves)) return(def_moves[[d]]$label)
  k <- ds_call("ds_active", NULL, cr)
  if (!is.null(k)) ds_call("ds_label", d, k) else d
}
mp_move_name <- function(cr, m) {
  if (identical(m, "Sig")) return(sig_moves[[kind_of(cr)]]$name %||% "Signature")
  sp <- ds_call("ds_spec", NULL, m)
  if (!is.null(sp)) return(sp$name)
  m
}

# Every move id a button can send (made once, like app.R's battle buttons)
mp_all_off <- function() unique(c(names(moves), "Sig", lo_call("lo_new_names", character(0))))
mp_btn_id  <- function(kind, m) paste0("mp_", kind, "_", gsub("[^A-Za-z0-9]", "_", m))

# ============================================================
# ---- Server ------------------------------------------------------
# ============================================================
mp_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  mp <- reactiveValues(db = NULL, side = NULL, code = NULL, row = NULL, err = NULL,
                       quiet = 0, net_trouble = FALSE, pick = NULL)
  me_id <- paste0("p", paste(sample(c(letters, 0:9), 16, replace = TRUE), collapse = ""))
  last_beat <- 0

  # Only redraw when something that matters changed (not on every check-in)
  row_sig <- function(r) if (is.null(r)) "" else paste(r$status, r$turn, is.null(r$host_move), is.null(r$guest_move),
                                                      r$host_ready, r$guest_ready, r$guest_id %||% "", r$winner %||% "")
  latest <- NULL   # the newest copy of the row, even when nothing on screen changed
  set_row <- function(r) {
    if (is.null(r) || is.character(r)) return()
    latest <<- r
    if (!identical(row_sig(r), row_sig(isolate(mp$row)))) { mp$row <- r; mp$pick <- NULL }
  }
  cur_row <- function() { r <- isolate(mp$row)
                          if (!is.null(latest) && identical(latest$code, r$code)) latest else r }
  db_do <- function(expr) {
    tryCatch({ v <- expr; mp$net_trouble <- FALSE; v },
             error = function(e) { mp$net_trouble <- TRUE; message("Online: ", conditionMessage(e)); NULL })
  }

  observeEvent(input$mp_open, {
    if (is.null(rv$player)) return()
    mp$db <- mp_open_db(); mp$side <- NULL; mp$code <- NULL; mp$row <- NULL; mp$err <- NULL; latest <<- NULL
    rv$stage <- "online"
  })
  back_to_hub <- function() {
    mp$side <- NULL; mp$code <- NULL; mp$row <- NULL; mp$err <- NULL; latest <<- NULL
    rv$stage <- "hub"
  }
  observeEvent(input$mp_back, back_to_hub())

  observeEvent(input$mp_host, {
    db <- mp$db; if (is.null(db) || is.null(rv$player)) return()
    r <- db_do(mp_host(db, me_id, input$mp_name, mp_snapshot(rv$player)))
    if (is.character(r)) { mp$err <- r; return() }
    if (is.null(r)) { mp$err <- "Couldn't reach the online server. Try again."; return() }
    mp$err <- NULL; mp$side <- "host"; mp$code <- r$code; mp$row <- r
  })

  observeEvent(input$mp_join, {
    db <- mp$db; if (is.null(db) || is.null(rv$player)) return()
    r <- db_do(mp_join(db, input$mp_code, me_id, input$mp_name, mp_snapshot(rv$player)))
    if (is.character(r)) { mp$err <- r; return() }
    if (is.null(r)) { mp$err <- "Couldn't reach the online server. Try again."; return() }
    mp$err <- NULL; mp$side <- "guest"; mp$code <- r$code; mp$row <- r
  })

  observeEvent(input$mp_ready, {
    if (is.null(mp$code)) return()
    r <- db_do(mp_set_ready(mp$db, mp$code, mp$side))
    if (!is.null(r)) set_row(r)
  })

  observeEvent(input$mp_leave, {
    r <- db_do(mp_leave(mp$db, cur_row(), mp$side))
    if (!is.null(r) && identical(r$status, "done") && identical(r$end_reason, "cancelled")) return(back_to_hub())
    if (!is.null(r)) set_row(r)
  })

  # Picks
  submit <- function(m) {
    r <- cur_row(); side <- mp$side
    if (is.null(r) || !identical(r$status, "battle") || !is.null(r[[paste0(side, "_move")]])) return()
    st <- mp_unpack(r$state); if (is.null(st)) return()
    mine <- st[[side]]
    on_off <- identical(st$offense, side)
    ok <- if (on_off) mp_valid_off(mine, m) else mp_valid_def(mine, m)
    if (!ok) return()
    res <- db_do(mp_submit(mp$db, r, side, m))
    if (!is.null(res)) { set_row(res); mp$pick <- m }
  }
  lapply(mp_all_off(), function(m) observeEvent(input[[mp_btn_id("off", m)]], submit(m)))
  lapply(names(def_moves), function(d) observeEvent(input[[mp_btn_id("def", d)]], submit(d)))
  observeEvent(input$mp_def_Spec, {
    r <- cur_row(); st <- mp_unpack(r$state); if (is.null(st)) return()
    sp <- ds_call("ds_ready", NULL, st[[mp$side]]); if (!is.null(sp)) submit(sp)
  })

  # ---- The poll: read the room every 1.5 seconds while online -------------
  observe({
    if (!identical(rv$stage, "online") || is.null(mp$code) || is.null(mp$db)) return()
    if (identical(isolate(mp$row)$status, "done")) return()   # game over: stop reading
    invalidateLater(MP_POLL_MS)
    isolate({
      db <- mp$db; side <- mp$side; code <- mp$code
      now <- as.numeric(Sys.time())
      if (now - last_beat >= MP_BEAT_SECS) {
        if (!is.null(db_do(mp_beat(db, code, side)))) last_beat <<- now
      }
      r <- db_do(mp_fetch(db, code))
      if (is.null(r)) return()
      if (side == "host") r <- db_do(mp_start_if_ready(db, r)) %||% r
      r <- db_do(mp_try_resolve(db, r)) %||% r
      r <- db_do(mp_check_left(db, r, side)) %||% r
      q <- mp_other_quiet(r, side)
      mp$quiet <- if (r$status %in% c("lobby", "battle") && q > MP_WARN_SECS) ceiling(max(0, MP_LEFT_SECS - q)) else 0
      set_row(r)
    })
  })

  # ---- What's on screen -----------------------------------------------------
  output$mp_status <- renderUI({
    tagList(
      if (mp$quiet > 0) div(class = "mp-warn",
        sprintf("Your opponent's game stopped answering. If they don't come back, you win in %d seconds.", mp$quiet)),
      if (isTRUE(mp$net_trouble)) div(class = "mp-warn", "Connection trouble. Still trying..."))
  })

  output$mp_body <- renderUI({
    p <- rv$player
    if (is.null(mp$db)) {
      return(div(class = "card", div(class = "who", "Online"), h3("Play online (1v1)"),
                 div(class = "stats", "Online play isn't set up on this copy of the game yet. The README's Online multiplayer section has the one-time setup."),
                 actionButton("mp_back", "Back to the Coach Center")))
    }
    r <- mp$row; side <- mp$side
    # Menu: host or join
    if (is.null(r)) {
      return(tagList(
        div(class = "card",
            div(class = "who", "Online"), h3("Play online (1v1)"),
            div(class = "stats", sprintf("You'll play with %s (Lv %d), just as it is in your save. Online games don't give XP or coins yet.",
                                         p$name, p$level)),
            textInput("mp_name", "Your name (your opponent sees it)", value = isolate(input$mp_name) %||% "Coach", width = "100%"),
            actionButton("mp_host", "Host a game", class = "btn-sig"),
            tags$hr(),
            textInput("mp_code", "Got a code? Type it here", value = "", placeholder = "ABC123", width = "100%"),
            actionButton("mp_join", "Join"),
            if (!is.null(mp$err)) div(class = "mp-err", mp$err),
            if (identical(mp$db$kind, "local")) div(class = "stats", style = "margin-top:8px",
              "Test mode: this is a pretend server inside R. Open a second tab on this computer to join.")),
        actionButton("mp_back", "Back to the Coach Center", class = "btn-quiet")))
    }
    me_name  <- r[[paste0(side, "_name")]] %||% "You"
    opp_name <- r[[paste0(mp_other(side), "_name")]] %||% "Your opponent"

    if (identical(r$status, "waiting")) {
      return(div(class = "card",
                 div(class = "who", "Your room"),
                 div(class = "mp-code", r$code),
                 div(class = "mp-wait", "Send this code to your friend. They open Play online, type it and tap Join."),
                 div(class = "mp-wait", "Waiting for them to join..."),
                 br(), actionButton("mp_leave", "Close the room", class = "btn-quiet")))
    }

    if (identical(r$status, "lobby")) {
      mine <- mp_unpack(r[[paste0(side, "_creature")]]); theirs <- mp_unpack(r[[paste0(mp_other(side), "_creature")]])
      i_ready <- isTRUE(r[[paste0(side, "_ready")]]); they_ready <- isTRUE(r[[paste0(mp_other(side), "_ready")]])
      return(tagList(
        div(class = "who", sprintf("Room %s", r$code)),
        fluidRow(column(6, mp_lobby_card(mine, paste(me_name, "(you)"), i_ready)),
                 column(6, mp_lobby_card(theirs, opp_name, they_ready))),
        if (!i_ready) actionButton("mp_ready", "Ready", class = "btn-sig")
        else div(class = "mp-lock", sprintf("You're ready. Waiting for %s...", opp_name)),
        actionButton("mp_leave", "Leave game", class = "btn-quiet")))
    }

    st <- mp_unpack(r$state)
    if (identical(r$status, "done")) {
      won <- identical(r$winner, side)
      head <- if (is.null(r$winner)) "The room closed."
              else if (won) sprintf("YOU WIN! %d-%d", st[[side]]$points %||% 0, st[[mp_other(side)]]$points %||% 0)
              else sprintf("You lost %d-%d", st[[side]]$points %||% 0, st[[mp_other(side)]]$points %||% 0)
      why <- switch(r$end_reason %||% "",
                    left    = if (won) sprintf("%s's game stopped answering for a minute, so the win is yours.", opp_name)
                              else "Your game stopped answering for a minute, so the game went to your opponent.",
                    forfeit = if (won) sprintf("%s left the game.", opp_name) else "You left the game.",
                    NULL)
      return(tagList(
        div(class = paste("result", if (won) "win" else "lose"), head),
        div(class = "summary", if (!is.null(why)) div(why), div("Online games don't give XP or coins yet.")),
        if (!is.null(st)) div(class = "log", lapply(head(st$log, MP_LOG_LINES), div)),
        actionButton("mp_back", "Back to the Coach Center")))
    }

    # Battle
    if (is.null(st)) return(div(class = "card", "Loading the game..."))
    mine <- st[[side]]; theirs <- st[[mp_other(side)]]
    my_ball <- identical(st$offense, side)
    picked <- r[[paste0(side, "_move")]] %||% mp$pick
    they_in <- !is.null(r[[paste0(mp_other(side), "_move")]])
    controls <- if (!is.null(picked)) {
      div(class = "mp-lock", sprintf("Locked in: %s. %s", mp_move_name(mine, picked),
          if (they_in) "Playing it out..." else sprintf("Waiting for %s to pick...", opp_name)))
    } else if (my_ball) {
      tagList(div(class = "mp-prompt", sprintf("Your ball. Pick a shot. %s picks a defense you can't see.", opp_name)),
              div(class = "off-group", lapply(mp_off_moves(mine), function(m)
                actionButton(mp_btn_id("off", m), mp_off_label(mine, m), class = if (m == "Sig") "btn-sig" else NULL))))
    } else {
      dm <- mp_def_moves(mine)
      tagList(div(class = "mp-prompt", sprintf("%s's ball. Pick a defense. They pick a shot you can't see.", opp_name)),
              div(class = "def-group", lapply(dm, function(d)
                actionButton(if (d %in% names(def_moves)) mp_btn_id("def", d) else "mp_def_Spec",
                             mp_def_label(mine, d), class = "btn-def"))),
              ds_call("ds_status_line", NULL, mine))
    }
    tagList(
      div(class = "who", sprintf("Online  |  Room %s  |  First to %d", r$code, st$target)),
      fluidRow(class = "cards-row",
               column(6, battle_card(mine, paste(me_name, "(you)"), st$target, ball = my_ball)),
               column(6, battle_card(theirs, opp_name, st$target, ball = !my_ball))),
      if (they_in && is.null(picked)) div(class = "stats", sprintf("%s has picked.", opp_name)),
      controls,
      div(class = "log", lapply(head(st$log, MP_LOG_LINES), div)),
      actionButton("mp_leave", "Leave game (you lose)", class = "btn-quiet"))
  })
  invisible(mp)   # for multiplayer_test.R
}
