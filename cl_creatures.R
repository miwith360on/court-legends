# Court Legends: four route creatures and the optional Crownstorm quest.
# Load after type_matchups.R, gameboy_battle.R and living_world.R.
CL_LEGACY_KINDS <- names(species)
CL_CREATURE_SPECIES <- list(
  Swatodile = list(shooting = 52, speed = 56, defense = 89, stamina = 126),
  Roodunk = list(shooting = 53, speed = 87, defense = 58, stamina = 110),
  Slidewing = list(shooting = 59, speed = 78, defense = 81, stamina = 93),
  Twisterhoop = list(shooting = 73, speed = 86, defense = 56, stamina = 94),
  Crownstorm = list(shooting = 80, speed = 88, defense = 57, stamina = 100)
)
CL_CREATURE_SIGS <- list(
  Swatodile = list(name = "Swamp Slam", stat = "defense", base = .57, pts = 2,
                   cost = 24, effect = "drain", desc = "A center's putback that drains 25 stamina"),
  Roodunk = list(name = "Rim Hop", stat = "speed", base = .63, pts = 2,
                 cost = 25, effect = "drain", desc = "A running dunk that drains 25 stamina"),
  Slidewing = list(name = "Ice Glide", stat = "defense", base = .56, pts = 2,
                   cost = 23, effect = "ankle", desc = "A sliding finish that ignores defense"),
  Twisterhoop = list(name = "Cyclone Three", stat = "shooting", base = .43, pts = 3,
                     cost = 23, desc = "A wind-up three with extra arc"),
  Crownstorm = list(name = "Crown Shot", stat = "shooting", base = .32, pts = 4,
                    cost = 29, desc = "A high-arcing four-pointer")
)
CL_CREATURE_TYPES <- c(Swatodile = "Water", Roodunk = "Earth", Slidewing = "Ice",
                        Twisterhoop = "Wind", Crownstorm = "Wind")
CL_CREATURE_SPRITES <- list(
  Swatodile = c("........00...", "..000000110..", ".011111111000", "0111211111110", "0111111102020", ".00000110000.", ".....011110..", "....0111110..", "...011101110.", "...0000.0000."),
  Roodunk = c(".....0.0.....", ".....1.1.....", ".....010..00.", ".....011.0220", ".....01200220", "...001110.00.", "..0111110....", ".01111110....", "011110110....", "00000.000...."),
  Slidewing = c(".....000.....", "....01110....", "....01220....", "...0113200...", "...0133320...", "..011333110..", ".01113331110.", "..011333110..", "...0111110...", "...000.000..."),
  Twisterhoop = c("..000000000..", ".01222122210.", "..011001110..", "...0122200...", "....01110....", ".....012210..", "....011100...", ".....0120....", "......00....."),
  Crownstorm = c("..0...0...0..", "..01.010.10..", "..012121210..", "...0111110...", "..000000000..", ".01222122210.", "..012321110..", "...0112110...", "....01210....", ".....000.....")
)

# Use named replacement to keep registration idempotent.
cl_register_creatures <- function() {
  species[names(CL_CREATURE_SPECIES)] <<- CL_CREATURE_SPECIES
  sig_moves[names(CL_CREATURE_SIGS)] <<- CL_CREATURE_SIGS
  if (exists("TM_TYPES")) TM_TYPES[names(CL_CREATURE_TYPES)] <<- CL_CREATURE_TYPES
  if (exists("GB_SPRITES")) GB_SPRITES[names(CL_CREATURE_SPRITES)] <<- CL_CREATURE_SPRITES
  invisible(TRUE)
}

cl_has_crownstorm <- function(p) {
  squad <- c(list(p), p$bench)
  any(vapply(squad, function(cr) identical(kind_of(cr), "Crownstorm"), logical(1)))
}
cl_crown_ready <- function(p) {
  all(c("Shooting Badge", "Speed Badge") %in% p$badges) && !cl_has_crownstorm(p)
}

cl_grass_hint <- function(map, p, night) {
  if (!identical(map, "route2") || is.null(p) || cl_has_crownstorm(p)) return(NULL)
  if (!cl_crown_ready(p)) return("A chalk crown by the river reads: Two gym badges open the Crownstorm challenge.")
  if (!isTRUE(night)) return("The chalk crown is warm. Come back to Route 2 after 8 PM to look for Crownstorm.")
  "The wind is picking up. Crownstorm can appear in the Route 2 grass tonight."
}

# Only call this for a true wild battle, after the existing grass/rival roll.
# Keep the living-world's legacy pool; add new route encounters separately.
cl_wild_kind <- function(map, p, night = FALSE, awake = CL_LEGACY_KINDS,
                         event_roll = stats::runif(1)) {
  if (identical(map, "route2") && isTRUE(night) &&
      cl_crown_ready(p) && event_roll < .20) return("Crownstorm")
  extra <- if (identical(map, "route1") && !isTRUE(night)) {
    c("Roodunk", "Twisterhoop")
  } else if (identical(map, "route2")) {
    if (isTRUE(night)) c("Slidewing", "Twisterhoop") else c("Swatodile", "Slidewing")
  } else character(0)
  if (length(extra) && event_roll < .40) return(extra[[sample.int(length(extra), 1L)]])
  base <- intersect(awake, CL_LEGACY_KINDS)
  if (!length(base)) base <- CL_LEGACY_KINDS
  base[[sample.int(length(base), 1L)]]
}
