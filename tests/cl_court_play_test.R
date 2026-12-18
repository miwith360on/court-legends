# Run from repo root: Rscript tests/cl_court_play_test.R
source("cl_court_play.R")
stopifnot(cl_court_type("city") == "blacktop",
          cl_court_type("city", TRUE) == "hardwood",
          cl_court_type("gym2") == "hardwood",
          cl_court_type("route1") == "park",
          cl_plan_key("bogus") == "balanced",
          isTRUE(all.equal(cl_court_shot_mod("rainy_park", "paint", "Drive", TRUE), .07)),
          isTRUE(all.equal(cl_court_shot_mod("rainy_park", "lock", "Drive", FALSE), -.01)),
          cl_court_shot_mod("hardwood", "balanced", "Three", TRUE) == .02)
p <- list(points = 6, shooting = 80, name = "Blazehoop")
yes <- function() 0
no <- function() .99
stopifnot(cl_and_one(p, "Block", TRUE, "Drive", TRUE, yes)$att$points == 7,
          cl_and_one(p, "Block", TRUE, "Drive", TRUE, no)$att$points == 6,
          cl_and_one(p, "Rest", TRUE, "Drive", TRUE, yes)$att$points == 6,
          cl_and_one(p, "Block", TRUE, "Drive", FALSE, yes)$att$points == 6,
          cl_and_one(p, "Block", FALSE, "Three", TRUE, yes)$att$points == 6)
base <- function(att, def, off_move, def_move) {
  ctx <- attr(att, "cl_play_context", exact = TRUE)
  stopifnot(identical(ctx$court, "hardwood"),
            identical(ctx$plan, "arc"), isTRUE(ctx$player_attacks))
  list(att = att, def = def, msg = "test")
}
r <- cl_play_resolve(base, p, list(), "Three", "Contest", "hardwood", "arc", TRUE)
stopifnot(identical(r$att, p))
cat("Court play checks passed\n")

stopifnot(cl_court_type("town", rainy=TRUE) == "rainy_park", cl_court_type("town") == "park", cl_court_type("town", TRUE, TRUE) == "hardwood", cl_court_shot_mod("park", "balanced", "Three", TRUE)==0)
