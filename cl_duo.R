# Court Legends: wild 2v2 crews and optional one-pass combo plays.
# No changes to saved objects or Living World. Candidate species use the
# caller's existing time-aware selector rather than introducing another pool.
cl_duo_crews <- list(
  list(name = "Baseline Bandits", persona = c("Gunner", "Slasher")),
  list(name = "Backboard Crew", persona = c("Grinder", "Clutch")),
  list(name = "Corner Cutters", persona = c("Slasher", "Hothead"))
)

cl_duo_pick_crew <- function(make, pick_kind, level,
                            crew_index = sample.int(length(cl_duo_crews), 1L)) {
  crew <- cl_duo_crews[[crew_index]]
  opponents <- lapply(seq_len(2L), function(slot) {
    # Keep the normal pickup level range; styles distinguish rival crews.
    opponent <- make(max(1, level + sample(c(-1L, 0L), 1L)), kind = pick_kind())
    opponent$persona <- crew$persona[[slot]]
    opponent
  })
  list(name = crew$name, opponents = opponents)
}

cl_duo_plays <- list(
  "Pick & Roll" = list(move = "Drive", cost = 8, boost = 22),
  "Give & Go" = list(move = "Jumper", cost = 5, boost = 19),
  "Alley-oop" = list(move = "Drive", cost = 13, boost = 28)
)

cl_duo_play_codes <- function(team, slot, assisted, allowed) {
  if (isTRUE(assisted) || length(team) != 2L || !slot %in% 1:2) return(character())
  passer <- team[[slot]]
  receiver <- team[[3L - slot]]
  names(Filter(function(play) {
    isTRUE(passer$stamina >= play$cost) && isTRUE(allowed(receiver, play$move))
  }, cl_duo_plays))
}

cl_duo_get_play <- function(code, team, slot, assisted, allowed) {
  if (!code %in% cl_duo_play_codes(team, slot, assisted, allowed)) return(NULL)
  cl_duo_plays[[code]]
}
