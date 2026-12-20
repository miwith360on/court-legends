# ============================================================
# Court Legends  -  Scout Book (its own module)
#
# A collection log for every creature in the game: the 6 species and their
# evolved forms (18 entries in all). Each species line shows its type, its
# best stat, when it's out (day or night only), how it evolves, and which of
# its forms you've seen and recruited.
#
#   Seen:       you finished a game against it (1v1, 2v2 or league).
#   Recruited:  it's been on your squad, or it hangs in your Hall of Fame.
#   Not seen:   the entry shows ??? until you've played one.
#
# The book belongs to the coach, so it stays with you when you swap creatures.
# It starts counting from the day this file is added; your current squad (and
# any Hall of Fame banners) count as recruited right away.
#
# How it plugs in: this file wraps finish_battle() from app.R, and sb_server()
# draws the Scout Book card in the Coach Center. Take this file away and the
# log stays in the save, just out of sight.
# ============================================================

COACH_FIELDS <- unique(c(COACH_FIELDS, "scout"))

SB_STAT_NAMES <- c(shooting = "Shooting", speed = "Speed", defense = "Defense")

# The species and their forms, in order: base, Lv 10 form, Lv 25 form
sb_lines <- function() {
  forms <- get0("EVO_FORMS", ifnotfound = list())
  out <- lapply(names(species), function(k) c(k, forms[[k]] %||% character(0)))
  names(out) <- names(species)
  out
}

# The Scout Book name of a creature: its species, or its evolved form
sb_entry <- function(cr) {
  if (is.null(cr)) return(NULL)
  k <- kind_of(cr)
  if (is.null(k)) return(NULL)
  base <- if (k %in% names(species)) k else ev_call("evo_base_of", NULL, k)
  if (is.null(base) || !(base %in% names(species))) return(NULL)
  forms <- sb_lines()[[base]]
  stage <- suppressWarnings(as.integer(cr[["evo"]] %||% 0))
  if (length(stage) != 1 || is.na(stage)) stage <- 0L
  if (cr$name %in% forms) return(cr$name)            # a CPU or recruit with its form's name
  forms[[min(length(forms), stage + 1)]]             # a created creature keeps its own name
}

sb_book <- function(p) {
  b <- p$scout
  if (!is.list(b)) b <- list(seen = character(0), caught = character(0))
  b$seen   <- b$seen   %||% character(0)
  b$caught <- b$caught %||% character(0)
  b
}

# Everyone on your squad right now, plus Hall of Fame banners
sb_squad_entries <- function(p) {
  crs <- c(list(p), p$bench %||% list())
  e <- unlist(lapply(crs, sb_entry))
  hof <- unlist(lapply(p$hof %||% list(), function(b) b$species))
  unique(c(e, hof[hof %in% unlist(sb_lines())]))
}

sb_note <- function(p, cpu) {
  b <- sb_book(p)
  b$seen   <- unique(c(b$seen, sb_entry(cpu)))
  b$caught <- unique(c(b$caught, sb_squad_entries(p)))
  p$scout <- b
  p
}

# Wrap finish_battle() once: every finished game goes in the book
if (!isTRUE(attr(finish_battle, "sb_wrapped"))) {
  sb_base_finish <- finish_battle
  finish_battle <- function(p, cpu, won) {
    out <- sb_base_finish(p, cpu, won)
    # Only the active creature carries the coach's stuff (a 2v2 partner doesn't)
    if (is.null(out$player$coins)) return(out)
    tryCatch({ out$player <- sb_note(out$player, cpu); out }, error = function(e) out)
  }
  attr(finish_battle, "sb_wrapped") <- TRUE
}

# ---- What each species line says -------------------------------------------
sb_best_stat <- function(k) {
  s <- unlist(species[[k]][names(SB_STAT_NAMES)])
  top <- names(which.max(s))
  sprintf("%s %d", SB_STAT_NAMES[[top]], s[[top]])
}

sb_when <- function(k) {
  night <- get0("LW_NIGHT_KINDS", ifnotfound = character(0))
  if (k %in% night) "Night only (8 PM to 6 AM)" else "Daytime"
}

sb_where <- function(k) if (k %in% STARTERS) "Starter, also wild" else "Wild only"

sb_type <- function(k) {
  if (!exists("tm_type", mode = "function")) return(NULL)
  t <- tryCatch(tm_type(list(name = k, species = k)), error = function(e) NA)
  if (is.na(t)) NULL else t
}

sb_line_ui <- function(k, forms, b) {
  seen_any <- any(forms %in% c(b$seen, b$caught))
  levels <- c("", sprintf("Lv %d", get0("EVO_LEVELS", ifnotfound = c(10, 25))))
  chain <- vapply(seq_along(forms), function(i) {
    f <- forms[[i]]
    mark <- if (f %in% b$caught) " [recruited]" else if (f %in% b$seen) " [seen]" else ""
    nm <- if (f %in% c(b$seen, b$caught)) f else "???"
    if (i == 1) paste0(nm, mark) else sprintf("%s: %s%s", levels[[i]], nm, mark)
  }, "")
  if (!seen_any) {
    return(div(class = "shop-item", div(div(class = "name", "???"),
      div(class = "desc", sprintf("Not seen yet. %s.", sb_when(k))))))
  }
  t <- sb_type(k)
  div(class = "shop-item",
      div(div(class = "name", k),
          div(class = "desc", paste(c(if (!is.null(t)) sprintf("Type: %s", t),
                                      sprintf("Best stat: %s", sb_best_stat(k)),
                                      sb_when(k), sb_where(k)), collapse = "  |  ")),
          div(class = "desc", paste("Evolves:", paste(chain, collapse = " > ")))))
}

sb_server <- function(input, output, rv) {
  output$sb_card <- renderUI({
    p <- rv$player
    req(p)
    b <- sb_book(p)
    b$caught <- unique(c(b$caught, sb_squad_entries(p)))   # your squad always counts
    lines <- sb_lines()
    all <- unlist(lines)
    n_seen <- sum(all %in% c(b$seen, b$caught))
    n_got  <- sum(all %in% b$caught)
    div(class = "card", style = "border-color:#58a6ff",
        div(class = "who", style = "color:#58a6ff",
            sprintf("Scout Book  |  Seen %d/%d  |  Recruited %d/%d", n_seen, length(all), n_got, length(all))),
        lapply(names(lines), function(k) sb_line_ui(k, lines[[k]], b)),
        div(class = "stats", "Play a creature to add it to the book. Recruit it to mark it as yours."))
  })
}
