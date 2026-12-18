# Scout Book and Trophy Case. Coach state; no battle or stat bonuses.
cl_progress_num <- function(x) {
  if (length(x) == 1L && is.numeric(x) && is.finite(x)) as.numeric(x) else 0
}

cl_progress_state <- function(p) {
  z <- p[["court_progress"]]
  if (!is.list(z)) z <- list()
  if (!is.list(z[["scout"]])) z$scout <- list()
  if (!is.character(z[["earned"]])) z$earned <- character()
  z$duo_wins <- cl_progress_num(z[["duo_wins"]])
  z
}

cl_progress_catalog <- c(first_win = "First Bucket | Win your first game",
  ten_wins = "Court Regular | Win ten games", first_badge = "Badge Collector | Earn a gym badge",
  first_duo = "Better Together | Win a 2v2 game",
  five_scouts = "Film Student | Finish games against five different creatures")

cl_progress_eligible <- function(p, z = cl_progress_state(p)) {
  names(cl_progress_catalog)[c(cl_progress_num(p[["wins"]]) >= 1,
    cl_progress_num(p[["wins"]]) >= 10, length(p[["badges"]]) > 0,
    z$duo_wins >= 1, length(z$scout) >= 5)]
}

cl_progress_record <- function(p, opponents, won, mode = c("1v1", "2v2")) {
  mode <- match.arg(mode)
  z <- cl_progress_state(p)
  before <- z$earned
  for (label in unique(trimws(as.character(opponents)))) {
    if (is.na(label) || !nzchar(label)) next
    row <- z$scout[[label]]
    if (!is.list(row)) row <- list()
    stat <- if (isTRUE(won)) "wins" else "losses"
    row[[stat]] <- cl_progress_num(row[[stat]]) + 1
    row$last_mode <- mode
    z$scout[[label]] <- row
  }
  if (mode == "2v2" && isTRUE(won)) z$duo_wins <- z$duo_wins + 1
  z$earned <- union(before, cl_progress_eligible(p, z))
  p$court_progress <- z
  unlocked <- setdiff(z$earned, before)
  lines <- if (length(unlocked)) paste("TROPHY:", sub(" [|].*$", "", unname(cl_progress_catalog[unlocked]))) else character()
  list(p = p, lines = lines)
}

cl_progress_cards <- function(p) {
  if (is.null(p)) return(NULL)
  z <- cl_progress_state(p)
  earned <- union(z$earned, cl_progress_eligible(p, z))
  scout <- sort(names(z$scout))
  shiny::tagList(
    shiny::tags$details(class = "cl-block",
      shiny::tags$summary(class = "cl-head", sprintf("Scout Book (%d logged)", length(scout))),
      if (!length(scout)) shiny::div(class = "stats", "Finish a game to log its opponents. Earlier matchups aren't imported."),
      lapply(scout, function(label) {
        row <- z$scout[[label]]
        shiny::div(class = "stats", sprintf("%s · %d wins / %d losses · last played %s",
          label, cl_progress_num(row[["wins"]]), cl_progress_num(row[["losses"]]), row[["last_mode"]]))
      })),
    shiny::tags$details(class = "cl-block",
      shiny::tags$summary(class = "cl-head",
        sprintf("Trophy Case (%d / %d)", sum(names(cl_progress_catalog) %in% earned), length(cl_progress_catalog))),
      lapply(names(cl_progress_catalog), function(key) {
        shiny::div(class = "stats",
          if (key %in% earned) "Unlocked · " else "Locked · ", unname(cl_progress_catalog[[key]]))
      })))
}
