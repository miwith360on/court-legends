# ============================================================
# Court Legends  -  And-ones (its own module)
#
# Rare, like a critical hit: a drive that goes in through contact gets a free
# throw for a bonus point.
#
#   When:      a made drive (Drive, a move learned off Drive, or a signature
#              that isn't a jump shot) against a defender who played Contest,
#              Block or Steal (or a specialty built on them). Not against Rest
#              or a defender too tired to play D: nobody touched you.
#   How often: 3% plus (speed - shooting) / 300 when speed is the higher stat.
#              Slashers get them more often than shooters:
#                Blazehoop about 3%, Dunkadon and Swishtail about 8%,
#                Zoomander about 13%. (It's a chance, so it stays between 0%
#                and 20%; the stats themselves have no cap.)
#   The free throw: goes in 55% + shooting / 400 of the time (Blazehoop about
#              76%, Glasshog about 67%). Make it for +1.
#
# Same rule for you and the CPU. It can push a score past the target, which
# still wins the game.
#
# How it plugs in: this file wraps resolve_possession() from app.R. Take this
# file away and drives are worth 2 again, always.
# ============================================================

AO_BASE   <- 0.03
AO_SLOPE  <- 1 / 300
AO_MAX    <- 0.20
AO_FT     <- function(cr) max(0.30, min(0.95, 0.55 + (cr$shooting %||% 50) / 400))

ao_chance <- function(cr) {
  gap <- max(0, (cr$speed %||% 0) - (cr$shooting %||% 0))
  max(0, min(AO_MAX, AO_BASE + gap * AO_SLOPE))
}

ao_is_drive <- function(att, off_move) {
  if (identical(off_move, "Sig")) {
    s <- sig_moves[[kind_of(att)]]
    return(!is.null(s) && !identical(s$stat, "shooting") && (s$pts %||% 2) < 3)
  }
  identical(lo_call("lo_like", off_move, off_move), "Drive")
}

ao_after <- function(before, r, off_move) {
  if (!isTRUE(r$made) || is.null(r$att)) return(r)
  if (!(as.character(r$def_move %||% "") %in% c("Contest", "Block", "Steal"))) return(r)
  if (!ao_is_drive(before, off_move)) return(r)
  if (runif(1) >= ao_chance(before)) return(r)
  r$and1 <- TRUE
  if (runif(1) < AO_FT(before)) {
    r$att$points <- (r$att$points %||% 0) + 1
    r$msg <- paste(r$msg, sprintf("AND ONE! %s gets fouled on the way up and hits the free throw (+1).", r$att$name))
  } else {
    r$msg <- paste(r$msg, sprintf("AND ONE chance! %s gets fouled on the way up but misses the free throw.", r$att$name))
  }
  r
}

if (!isTRUE(attr(resolve_possession, "ao_wrapped"))) {
  ao_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    r <- ao_base_possession(att, def, off_move, def_move)
    tryCatch(ao_after(att, r, off_move), error = function(e) r)
  }
  attr(resolve_possession, "ao_wrapped") <- TRUE
}
