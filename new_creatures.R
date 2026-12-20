# ============================================================
# Court Legends  -  New creatures: Swatodile and Chargeback (its own module)
#
# The first two creatures from the "New creatures" card. Both are wild-only
# defenders you can meet in the tall grass in the daytime and recruit.
#
#   Swatodile   crocodile center. Water type.
#               SHT 50 | SPD 55 | DEF 90 | STA 125
#               Signature: Death Roll (post spin, 2 pts, drains 25 stamina)
#               Snap Shut: when it plays a plain Block against a drive, the jaws
#               close fast: the driver's shot loses about 8% (the stat it
#               drives with counts 16 lower for that one shot).
#
#   Chargeback  rhino lockdown defender. Earth type.
#               SHT 55 | SPD 62 | DEF 88 | STA 120
#               Signature: Bulldoze (power drive, 2 pts, plays off defense)
#               Take the Charge: when it plays a plain Contest against a drive,
#               it plants its feet. 15% of the time the driver runs it over and
#               gets called for a charge: turnover, no shot.
#
# Both traits only work on the plain Block or Contest, never on a defense
# specialty, so nothing stacks with the defense specialists. Same rules for
# you and the CPU: your Swatodile snaps shut on CPU drives, and a CPU
# Chargeback can take a charge on yours.
#
# They don't evolve yet and use the plain ball sprite in the Game Boy look.
# Stats, move names and trait numbers are placeholders.
#
# How it plugs in: this file adds the two species (and their signature moves,
# types, strength and weight) to the tables in app.R, type_matchups.R and
# weight_room.R, and wraps resolve_possession() for the two traits. Keep this
# file once you've recruited one: a save whose active creature is a species
# the game doesn't know won't load from a save code.
# ============================================================

NC_SPECIES <- list(
  Swatodile  = list(shooting = 50, speed = 55, defense = 90, stamina = 125),
  Chargeback = list(shooting = 55, speed = 62, defense = 88, stamina = 120)
)
NC_SIGS <- list(
  Swatodile  = list(name = "Death Roll", stat = "defense", base = 0.58, pts = 2, cost = 20,
                    effect = "drain", desc = "Post spin that drains 25 of their stamina"),
  Chargeback = list(name = "Bulldoze",   stat = "defense", base = 0.60, pts = 2, cost = 20,
                    desc = "Power drive straight through the paint")
)
NC_TYPES  <- c(Swatodile = "Water", Chargeback = "Earth")
NC_BODY   <- list(Swatodile = list(strength = 74, weight = 260), Chargeback = list(strength = 78, weight = 270))
NC_SNAP   <- 16     # Snap Shut: the driver's stat counts this much lower for the shot
NC_CHARGE <- 0.15   # Take the Charge

for (k in names(NC_SPECIES)) species[[k]] <- NC_SPECIES[[k]]
for (k in names(NC_SIGS)) sig_moves[[k]] <- NC_SIGS[[k]]
if (exists("TM_TYPES")) TM_TYPES <- c(TM_TYPES[setdiff(names(TM_TYPES), names(NC_TYPES))], NC_TYPES)
if (exists("WR_BASE")) for (k in names(NC_BODY)) WR_BASE[[k]] <- NC_BODY[[k]]

# Is this offense a drive (Drive, a move learned off Drive, or a non-shooting signature)?
nc_is_drive <- function(att, off_move) {
  if (identical(off_move, "Sig")) {
    s <- sig_moves[[kind_of(att)]]
    return(!is.null(s) && !identical(s$stat, "shooting") && !identical(s$effect, "ankle"))
  }
  identical(lo_call("lo_like", off_move, off_move), "Drive")
}

nc_base_kind <- function(cr) {
  k <- kind_of(cr)
  if (k %in% names(NC_SPECIES)) k else ""
}

if (!isTRUE(attr(resolve_possession, "nc_wrapped"))) {
  nc_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    dk <- tryCatch(nc_base_kind(def), error = function(e) "")
    drive <- dk != "" && isTRUE(tryCatch(nc_is_drive(att, off_move), error = function(e) FALSE))

    # Chargeback: Take the Charge (plain Contest only, needs the stamina for it)
    if (drive && dk == "Chargeback" && identical(def_move, "Contest") &&
        def$stamina >= def_moves$Contest$cost && runif(1) < NC_CHARGE) {
      cost <- if (identical(off_move, "Sig")) sig_moves[[kind_of(att)]]$cost else
              ((lo_call("lo_move", NULL, off_move) %||% moves[[off_move]])$cost %||% 20)
      if (att$stamina >= cost) {
        att$stamina <- att$stamina - ceiling(cost / 2)
        def$stamina <- def$stamina - def_moves$Contest$cost
        att$of_streak <- 0   # a turnover ends an On Fire streak (on_fire.R)
        msg <- sprintf("%s plants its feet... %s runs right into it. CHARGE! Turnover.", def$name, att$name)
        return(list(made = NA, stolen = TRUE, oreb = FALSE, def_move = "Contest", att = att, def = def, msg = msg))
      }
    }

    # Swatodile: Snap Shut (plain Block only)
    if (drive && dk == "Swatodile" && identical(def_move, "Block")) {
      st <- if (identical(off_move, "Sig")) sig_moves[[kind_of(att)]]$stat else
            (lo_call("lo_move", NULL, off_move) %||% moves[[off_move]])$stat %||% "speed"
      att[[st]] <- att[[st]] - NC_SNAP
      r <- nc_base_possession(att, def, off_move, def_move)
      if (!is.null(r$att)) r$att[[st]] <- r$att[[st]] + NC_SNAP
      if (!isTRUE(r$made) && !isTRUE(r$stolen)) r$msg <- paste(r$msg, sprintf("(%s snapped shut on the drive.)", def$name))
      return(r)
    }

    nc_base_possession(att, def, off_move, def_move)
  }
  attr(resolve_possession, "nc_wrapped") <- TRUE
}
