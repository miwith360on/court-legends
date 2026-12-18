# Court surface, next-game tactics, and contact finishes for Court Legends.
# No persistent state is required. Load using app.R's optional module loader.
cl_court_types <- list(
  park = list(label = "Dry park", drive = 0, arc = 0),
  rainy_park = list(label = "Rainy park", drive = .03, arc = -.02),
  blacktop = list(label = "Blacktop", drive = .02, arc = 0),
  hardwood = list(label = "Indoor hardwood", drive = 0, arc = .02)
)

cl_court_type <- function(map, moved_indoors = FALSE, rainy = FALSE) {
  if (isTRUE(moved_indoors) || map %in% c("gym", "gym2")) return("hardwood")
  if (identical(map, "city")) return("blacktop")
  if (isTRUE(rainy) && map %in% c("town", "route1", "route2", "riverside")) return("rainy_park")
  "park"
}

cl_game_plans <- c(
  Balanced = "balanced",
  "Attack the rim (+4 points of drive chance)" = "paint",
  "Let it fly (+4 points of three-point chance)" = "arc",
  "Lock the paint (-4 points to opponent drive chance)" = "lock"
)

cl_plan_key <- function(plan) {
  if (is.character(plan) && length(plan) == 1L && plan %in% unname(cl_game_plans)) plan else "balanced"
}

cl_plan_ui <- function() {
  shiny::selectInput("cl_game_plan", "Game plan for next tip-off",
                     choices = cl_game_plans, selected = "balanced", width = "100%")
}

cl_court_notice <- function(court, plan) {
  court_info <- cl_court_types[[court]]
  desc <- switch(court,
                 park = "No surface modifier.",
                 rainy_park = "Drives +3 percentage points; threes -2.",
                 blacktop = "Drives +2 percentage points.",
                 hardwood = "Threes +2 percentage points.")
  sprintf("%s: %s Game plan: %s.", court_info$label, desc,
          names(cl_game_plans)[match(cl_plan_key(plan), cl_game_plans)])
}

cl_court_shot_mod <- function(court, plan, off_key, player_attacks) {
  surface <- cl_court_types[[court]]
  drive <- identical(off_key, "Drive")
  arc <- identical(off_key, "Three")
  mod <- if (drive) surface$drive else if (arc) surface$arc else 0
  plan <- cl_plan_key(plan)
  if (isTRUE(player_attacks) && ((drive && plan == "paint") || (arc && plan == "arc"))) mod <- mod + .04
  if (!isTRUE(player_attacks) && drive && plan == "lock") mod <- mod - .04
  mod
}

cl_and_one <- function(att, def_move, contact, off_key, made, roll = function() stats::runif(1)) {
  if (!isTRUE(made) || !(isTRUE(contact) || identical(off_key, "Drive")) ||
      !(def_move %in% c("Contest", "Block"))) return(list(att = att, message = NULL))
  foul <- if (def_move == "Block") .13 else .07
  if (roll() >= foul) return(list(att = att, message = NULL))
  free_throw <- max(.40, min(.95, .60 + .003 * (att$shooting - 50)))
  scored <- roll() < free_throw
  if (scored) att$points <- att$points + 1
  list(att = att, message = if (scored) "AND ONE! Free throw good (+1)." else "AND ONE! Free throw missed.")
}

# Pass game context through existing four-argument resolver wrappers without
# changing their APIs or storing temporary context in saves.
cl_play_resolve <- function(base, att, def, off_move, def_move, court, plan, player_attacks) {
  attr(att, "cl_play_context") <- list(court = court, plan = plan, player_attacks = player_attacks)
  r <- base(att, def, off_move, def_move)
  attr(r$att, "cl_play_context") <- NULL
  r
}
