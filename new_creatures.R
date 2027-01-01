# ============================================================
# Court Legends  -  New creatures (its own module)
#
# The seven creatures from the "New creatures" card (Q's picks, named Dec 17).
# Each one is wild-only: meet it in the tall grass, beat it and recruit it.
#
#   Creature     Type   SHT SPD DEF STA  Out              Signature (pts)
#   Swatodile    Water   50  55  80 125  daytime          Death Roll (2, drains 25)
#   Chargeback   Earth   55  62  78 120  dawn and dusk    Bulldoze (2)
#   Roodunk      Volt    55  88  60 105  daytime          Pouch Slam (2, drains 25)
#   Slidewing    Ice     60  75  78 100  daytime          Ice Slide (2, ignores D)
#   Twisterhoop  Wind    78  82  55  95  daytime          Cyclone Spin (2, ignores D)
#   Box Out      Earth   50  50  85 140  daytime          Crate Crash (2, drains 25)
#   Nightswipe   Fire    68  92  62  95  night only       Shadow Step (2, ignores D)
#
#   Dawn is 6 to 8 AM and dusk is 6 to 8 PM (your own clock, living_world.R).
#   Night is 8 PM to 6 AM, like Glasshog and Zoomander.
#
# Traits. Each one only works on the plain move (never on a defense specialty),
# so nothing stacks with the defense specialists, and the CPU's creatures get
# the same traits as yours:
#   Swatodile    Snap Shut: its plain Block against a drive closes fast. The
#                driver's drive stat counts 16 lower for that shot (about -8%).
#   Chargeback   Take the Charge: its plain Contest against a drive draws a
#                charge 15% of the time: turnover, no shot.
#   Roodunk      Spring Legs: +8% on its own offensive rebounds.
#   Slidewing    Slide Step: its plain Contest slides in front of drives. The
#                driver's drive stat counts 10 lower for that shot (about -5%).
#   Twisterhoop  Spin Cycle: its drives spin around a plain Block. Its drive
#                stat counts 12 higher against a Block (about +6%).
#   Box Out      Box Out: when it's defending, the shooter's offensive rebound
#                chance drops 10%.
#   Nightswipe   Quick Hands: on its plain Steal, its speed counts 24 higher
#                for the steal roll (about +8% steal chance before the move's
#                own multiplier).
#
# Evolutions (evolutions.R): Lv 10 and Lv 25, same jumps as the first six.
#   Swatodile > Snapgator > Megagator        Chargeback > Ramhorn > Rhinoquake
#   Roodunk > Bounceroo > Skyroo             Slidewing > Glidewing > Glacierwing
#   Twisterhoop > Cyclonehoop > Tempesthoop  Box Out > Crate Keeper > Vaultbox
#   Nightswipe > Duskswipe > Moonswipe
# Each has its own Game Boy sprite (gameboy_battle.R); evolved forms get the
# darker stage looks like every other creature.
#
# How it plugs in: this file adds the species to the tables in app.R,
# type_matchups.R, weight_room.R, evolutions.R, living_world.R and
# gameboy_battle.R (whichever are loaded), wraps lw_awake_kinds() for
# Chargeback's hours, and wraps resolve_possession() and oreb_chance() for the
# traits. Keep this file once you've recruited one: a save whose active
# creature is a species the game doesn't know won't load from a save code.
# ============================================================

NC_SPECIES <- list(
  Swatodile     = list(shooting = 50, speed = 55, defense = 80, stamina = 125),   # defense 90 -> 80 (balance simulator, Jan 1 2027)
  Chargeback    = list(shooting = 55, speed = 62, defense = 78, stamina = 120),   # defense 88 -> 78 (balance simulator, Jan 1 2027)
  Roodunk       = list(shooting = 55, speed = 88, defense = 60, stamina = 105),
  Slidewing     = list(shooting = 60, speed = 75, defense = 78, stamina = 100),   # speed 80 -> 75 (balance simulator, Jan 1 2027)
  Twisterhoop   = list(shooting = 78, speed = 82, defense = 55, stamina = 95),
  "Box Out"     = list(shooting = 50, speed = 50, defense = 85, stamina = 140),
  Nightswipe    = list(shooting = 68, speed = 92, defense = 62, stamina = 95)
)
NC_SIGS <- list(
  Swatodile   = list(name = "Death Roll",   stat = "defense", base = 0.58, pts = 2, cost = 20, effect = "drain",
                     desc = "Post spin that drains 25 of their stamina"),
  Chargeback  = list(name = "Bulldoze",     stat = "defense", base = 0.60, pts = 2, cost = 20,
                     desc = "Power drive straight through the paint"),
  Roodunk     = list(name = "Pouch Slam",   stat = "speed",   base = 0.60, pts = 2, cost = 22, effect = "drain",
                     desc = "One hop from the free-throw line, drains 25 of their stamina"),
  Slidewing   = list(name = "Ice Slide",    stat = "speed",   base = 0.58, pts = 2, cost = 20, effect = "ankle",
                     desc = "Belly-slides under the defense, which doesn't matter on this one"),
  Twisterhoop = list(name = "Cyclone Spin", stat = "speed",   base = 0.60, pts = 2, cost = 20, effect = "ankle",
                     desc = "Spins through defenders, which don't matter on this one"),
  "Box Out"   = list(name = "Crate Crash",  stat = "defense", base = 0.60, pts = 2, cost = 20, effect = "drain",
                     desc = "Crashes the rim and drains 25 of their stamina"),
  Nightswipe  = list(name = "Shadow Step",  stat = "speed",   base = 0.60, pts = 2, cost = 20, effect = "ankle",
                     desc = "A step from the dark that ignores their defense")
)
NC_TYPES <- c(Swatodile = "Water", Chargeback = "Earth", Roodunk = "Volt", Slidewing = "Ice",
              Twisterhoop = "Wind", "Box Out" = "Earth", Nightswipe = "Fire")
NC_BODY <- list(
  Swatodile = list(strength = 74, weight = 260), Chargeback = list(strength = 78, weight = 270),
  Roodunk = list(strength = 66, weight = 205), Slidewing = list(strength = 58, weight = 190),
  Twisterhoop = list(strength = 56, weight = 180), "Box Out" = list(strength = 76, weight = 265),
  Nightswipe = list(strength = 52, weight = 170)
)
NC_FORMS <- list(
  Swatodile = c("Snapgator", "Megagator"),     Chargeback = c("Ramhorn", "Rhinoquake"),
  Roodunk = c("Bounceroo", "Skyroo"),          Slidewing = c("Glidewing", "Glacierwing"),
  Twisterhoop = c("Cyclonehoop", "Tempesthoop"), "Box Out" = c("Crate Keeper", "Vaultbox"),
  Nightswipe = c("Duskswipe", "Moonswipe")
)
NC_LEAN <- list(Swatodile = "defense", Chargeback = "defense", Roodunk = "speed", Slidewing = "all",
                Twisterhoop = "speed", "Box Out" = "defense", Nightswipe = "speed")
NC_NIGHT <- "Nightswipe"
NC_TWILIGHT <- "Chargeback"
NC_DAWN <- c(6, 8); NC_DUSK <- c(18, 20)   # 6 to 8 AM and 6 to 8 PM

NC_SNAP   <- 16     # Swatodile
NC_CHARGE <- 0.15   # Chargeback
NC_SPRING <- 0.08   # Roodunk
NC_SLIDE  <- 10     # Slidewing
NC_SPIN   <- 12     # Twisterhoop
NC_BOXOUT <- 0.10   # Box Out
NC_HANDS  <- 24     # Nightswipe

NC_SPRITES <- list(
  Swatodile = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "............0000......0000..............",
    "............0330......0330..............",
    "............02200000000220..............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022233000022020000222210........",
    "........0222203333020033330222100000000.",
    "........02222030030200300302221022222220",
    ".......022222200002202000022221022222200",
    ".......022222200002202000022221030303030",
    ".......000000000000000000000000000000000",
    ".......022222222222202222222221030303030",
    "........02222222222202222222211022222220",
    "........0222222222220222222221100000000.",
    "........022222222222022222221110........",
    "........022222222222022222211110........",
    ".........0222222222202222221110.........",
    "..........02222222220222211110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Chargeback = c(
    "........................................",
    "..........................0.............",
    ".........................00.............",
    "........................010.............",
    "........................0110............",
    ".......................01110............",
    "...........00..........011110...........",
    "...........0110.......0111110...........",
    "...........01100......01111110..........",
    "...........01100000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".......02222220000220200002222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    "........022222222222022222222110........",
    "........022222222222022222222110........",
    "........022222222222022222221110........",
    "........022222222222022222211110........",
    ".........0222222222202222221110.........",
    "..........02222222220222211110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Roodunk = c(
    "........................................",
    "..............00........00..............",
    ".............0110......0110.............",
    ".............0130......0310.............",
    ".............0130......0310.............",
    ".............0130......0310.............",
    ".............0130......0310.............",
    ".............0110......0110.............",
    ".............0110......0110.............",
    "...............0000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".......02222220000220200002222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    "........022222222222022222222110........",
    "........022222222222022222222110........",
    "........022222222222022222221110........",
    "........02222222222202222221110000......",
    ".........02222222222022222211101110.....",
    "..........02222222220222211110001110....",
    "..........02222222220222111110.0011100..",
    "...........022222222021111110...00111110",
    "............0011111101111100.....0000000",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Slidewing = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "...................0....................",
    "..................010...................",
    "..................0110..................",
    "..................01110.................",
    "...............0000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".....000222222000022020000222211000.....",
    "....01102222220000220200002222110110....",
    "...0111000000000000000000000000001110...",
    "..011110222222222222022222222211011110..",
    "..01110.022222222222022222222110.01110..",
    "..0110..022222222222022222222110..0110..",
    "..000...022222222222022222221110...000..",
    "........022222222222022222211110........",
    ".........0222222222202222221110.........",
    "..........02222222220222211110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Twisterhoop = c(
    "........000000000000000000000000........",
    "........011111111111111111111110........",
    "........000000000000000000000000........",
    ".........0000000000000000000............",
    ".........0111111111111111110............",
    ".........0000000000000000000............",
    ".............0000000000000..............",
    ".............0111111111110..............",
    ".............0000000000000..............",
    "...............0000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    "00000....0223333222202222222210....00000",
    "011110...0223333322202222222220...011110",
    "00000...022233000022020000222210...00000",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".......02222220000220200002222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    "........022222222222022222222110........",
    ".0000...022222222222022222222110...0000.",
    ".01110..022222222222022222221110..01110.",
    ".0000...022222222222022222211110...0000.",
    ".........0222222222202222221110.........",
    "..........02222222220222211110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  "Box Out" = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "......00........................00......",
    "......0220....................0220......",
    ".......02200................00220.......",
    "........022200............002220........",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02220000222220222000011110.......",
    ".......02220330222220222033011110.......",
    ".......02220330222220222033011110.......",
    ".......02220000222220222000011110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222200000000000002211110.......",
    ".......02222203333333333302211110.......",
    ".......02222200000000000002211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......02222222222220222222211110.......",
    ".......00000000000000000000000000.......",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Nightswipe = c(
    "........................................",
    "........................................",
    "........................................",
    "...........0................0...........",
    "...........00..............00...........",
    "...........010............010...........",
    "...........0110..........0110...........",
    "...........01110........01110...........",
    "...........011110......011110...........",
    "...............0000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0200000000000000000220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".......02222220000220200002222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    ".000....022222222222022222222110........",
    "03330...022222222222022222222110........",
    "033310..022222222222022222221110........",
    "0111110.022222222222022222211110........",
    ".0111110.0222222222202222221110.........",
    "..0111110.02222222220222211110..........",
    "...011110.02222222220222111110..........",
    "....00000..022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................")
)

# ---- Add them to the game's tables ---------------------------------------------
for (k in names(NC_SPECIES)) species[[k]] <- NC_SPECIES[[k]]
for (k in names(NC_SIGS)) sig_moves[[k]] <- NC_SIGS[[k]]
if (exists("TM_TYPES")) TM_TYPES <- c(TM_TYPES[setdiff(names(TM_TYPES), names(NC_TYPES))], NC_TYPES)
if (exists("WR_BASE")) for (k in names(NC_BODY)) WR_BASE[[k]] <- NC_BODY[[k]]
if (exists("EVO_FORMS")) for (k in names(NC_FORMS)) EVO_FORMS[[k]] <- NC_FORMS[[k]]
if (exists("EVO_LEAN")) for (k in names(NC_LEAN)) EVO_LEAN[[k]] <- NC_LEAN[[k]]
if (exists("GB_SPRITES")) for (k in names(NC_SPRITES)) GB_SPRITES[[k]] <- NC_SPRITES[[k]]
if (exists("LW_NIGHT_KINDS")) LW_NIGHT_KINDS <- unique(c(LW_NIGHT_KINDS, NC_NIGHT))

# ---- Chargeback only comes out at dawn and dusk -----------------------------------
nc_twilight <- function(rv) {
  h <- lw_hour(rv)
  (h >= NC_DAWN[1] && h < NC_DAWN[2]) || (h >= NC_DUSK[1] && h < NC_DUSK[2])
}
if (exists("lw_awake_kinds", mode = "function") && !isTRUE(attr(lw_awake_kinds, "nc_wrapped"))) {
  nc_base_awake <- lw_awake_kinds
  lw_awake_kinds <- function(rv) {
    k <- nc_base_awake(rv)
    if (!isTRUE(tryCatch(nc_twilight(rv), error = function(e) FALSE))) k <- setdiff(k, NC_TWILIGHT)
    else k <- unique(c(k, NC_TWILIGHT))
    k
  }
  attr(lw_awake_kinds, "nc_wrapped") <- TRUE
}

# ---- Traits ------------------------------------------------------------------------
nc_kind <- function(cr) { k <- kind_of(cr); if (length(k) == 1 && k %in% names(NC_SPECIES)) k else ev_call("evo_base_of", "", k) %||% "" }

# The move the offense runs, and the stat it uses
nc_move <- function(att, off_move) {
  if (identical(off_move, "Sig")) return(sig_moves[[kind_of(att)]])
  lo_call("lo_move", NULL, off_move) %||% moves[[off_move]]
}
# Is this offense a drive (Drive, a move learned off Drive, or a non-shooting signature)?
nc_is_drive <- function(att, off_move) {
  if (identical(off_move, "Sig")) {
    s <- sig_moves[[kind_of(att)]]
    return(!is.null(s) && !identical(s$stat, "shooting") && !identical(s$effect, "ankle"))
  }
  identical(lo_call("lo_like", off_move, off_move), "Drive")
}

if (!isTRUE(attr(resolve_possession, "nc_wrapped"))) {
  nc_base_possession <- resolve_possession
  resolve_possession <- function(att, def, off_move, def_move) {
    ak <- tryCatch(nc_kind(att), error = function(e) "")
    dk <- tryCatch(nc_kind(def), error = function(e) "")
    if (ak == "" && dk == "") return(nc_base_possession(att, def, off_move, def_move))
    drive <- isTRUE(tryCatch(nc_is_drive(att, off_move), error = function(e) FALSE))
    m <- tryCatch(nc_move(att, off_move), error = function(e) NULL)
    st <- m$stat %||% "speed"; if (is.na(st)) st <- "speed"

    # Chargeback: Take the Charge
    if (drive && dk == "Chargeback" && identical(def_move, "Contest") &&
        def$stamina >= def_moves$Contest$cost && att$stamina >= (m$cost %||% 20) && runif(1) < NC_CHARGE) {
      att$stamina <- att$stamina - ceiling((m$cost %||% 20) / 2)
      def$stamina <- def$stamina - def_moves$Contest$cost
      att$of_streak <- 0   # a turnover ends an On Fire streak (on_fire.R)
      msg <- sprintf("%s plants its feet... %s runs right into it. CHARGE! Turnover.", def$name, att$name)
      return(list(made = NA, stolen = TRUE, oreb = FALSE, def_move = "Contest", att = att, def = def, msg = msg))
    }

    # Stat changes for this one possession: list(who, stat, amount, note)
    adj <- list()
    if (drive && dk == "Swatodile" && identical(def_move, "Block"))
      adj <- c(adj, list(list("att", st, -NC_SNAP, sprintf("(%s snapped shut on the drive.)", def$name))))
    if (drive && dk == "Slidewing" && identical(def_move, "Contest"))
      adj <- c(adj, list(list("att", st, -NC_SLIDE, sprintf("(%s slid in front of the drive.)", def$name))))
    if (drive && ak == "Twisterhoop" && identical(def_move, "Block"))
      adj <- c(adj, list(list("att", st, NC_SPIN, sprintf("(%s spun around the block.)", att$name))))
    if (dk == "Nightswipe" && identical(def_move, "Steal"))
      adj <- c(adj, list(list("def", "speed", NC_HANDS, NULL)))
    if (!length(adj)) return(nc_base_possession(att, def, off_move, def_move))

    for (a in adj) if (a[[1]] == "att") att[[a[[2]]]] <- att[[a[[2]]]] + a[[3]] else def[[a[[2]]]] <- def[[a[[2]]]] + a[[3]]
    r <- nc_base_possession(att, def, off_move, def_move)
    for (a in adj) {
      if (a[[1]] == "att" && !is.null(r$att)) r$att[[a[[2]]]] <- r$att[[a[[2]]]] - a[[3]]
      if (a[[1]] == "def" && !is.null(r$def)) r$def[[a[[2]]]] <- r$def[[a[[2]]]] - a[[3]]
      if (!is.null(a[[4]]) && !isTRUE(r$stolen) && !is.na(r$made %||% NA)) r$msg <- paste(r$msg, a[[4]])
    }
    r
  }
  attr(resolve_possession, "nc_wrapped") <- TRUE
}

# Roodunk's Spring Legs and Box Out's Box Out
if (!isTRUE(attr(oreb_chance, "nc_wrapped"))) {
  nc_base_oreb <- oreb_chance
  oreb_chance <- function(att, def) {
    p <- nc_base_oreb(att, def)
    adj <- tryCatch((if (nc_kind(att) == "Roodunk") NC_SPRING else 0) - (if (nc_kind(def) == "Box Out") NC_BOXOUT else 0),
                    error = function(e) 0)
    if (adj == 0) p else max(0.02, min(0.95, p + adj))
  }
  attr(oreb_chance, "nc_wrapped") <- TRUE
}
