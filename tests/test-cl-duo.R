# Run at the repository root: Rscript tests/test-cl-duo.R
source("cl_duo.R")
set.seed(1)
kinds <- c("Glasshog", "Zoomander")
i <- 0L
pick_kind <- function() {
  i <<- i + 1L
  kinds[[i]]
}
make <- function(level, kind) list(level = level, species = kind)
crew <- cl_duo_pick_crew(make, pick_kind, 1L, crew_index = 1L)
stopifnot(identical(crew$name, "Baseline Bandits"), length(crew$opponents) == 2L,
          i == 2L, all(vapply(crew$opponents, function(x) x$level >= 1L, logical(1))),
          identical(vapply(crew$opponents, function(x) x$species, ""), kinds),
          identical(vapply(crew$opponents, function(x) x$persona, ""), c("Gunner", "Slasher")))
team <- list(list(stamina = 8L), list(stamina = 20L))
only_drive <- function(receiver, move) move == "Drive" && receiver$stamina >= 20L
stopifnot(identical(cl_duo_play_codes(team, 1L, FALSE, only_drive), "Pick & Roll"),
          length(cl_duo_play_codes(team, 1L, TRUE, only_drive)) == 0L,
          is.null(cl_duo_get_play("Alley-oop", team, 1L, FALSE, only_drive)),
          identical(cl_duo_get_play("Pick & Roll", team, 1L, FALSE, only_drive)$cost, 8))
