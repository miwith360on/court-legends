# Optional coach notebook: dialogue-only grudges, shareable text highlights and cosmetics.
CL_STYLE <- c(none = "No accessory", crown = "Gold crown", wave = "Blue wristband", star = "Retro star pin")
cl_style_key <- function(key) {
  if (is.character(key) && length(key) == 1L && !is.na(key) && key %in% names(CL_STYLE)) key else "none"
}
cl_notebook_result <- function(p, opponent, label, won, player_pts, cpu_pts, log, mode = "1v1") {
  n <- p$court_notebook %||% list()
  if (is.character(opponent) && length(opponent) == 1L && nzchar(opponent)) {
    g <- n$grudges[[opponent]] %||% list(wins = 0L, losses = 0L, streak = 0L)
    if (won) {
      g$wins <- g$wins + 1L
      g$streak <- g$streak + 1L
    } else {
      g$losses <- g$losses + 1L
      g$streak <- 0L
    }
    g$last <- sprintf("%d-%d", player_pts, cpu_pts)
    n$grudges[[opponent]] <- g
  }
  plays <- head(as.character(log), 100L)
  good <- plays[grepl("BUCKET|ON FIRE|AND.ONE|BLOCK|STEAL|SWINGS IT|REBOUND", plays, ignore.case = TRUE)]
  entry <- list(title = sprintf("%s vs %s | %s %d-%d", mode, label, if (won) "Won" else "Lost", player_pts, cpu_pts),
                plays = rev(head(unique(c(good, plays)), 6L)))
  n$tapes <- head(c(list(entry), n$tapes %||% list()), 5L)
  p$court_notebook <- n
  p
}
cl_grudge_line <- function(p, opponent) {
  if (is.null(opponent)) return(NULL)
  g <- p$court_notebook$grudges[[opponent]]
  if (is.null(g)) return(NULL)
  if (g$streak >= 2L) return(sprintf("%s: You got the last two. I want that one back.", opponent))
  if (g$wins > 0L && g$streak > 0L) return(sprintf("%s: I remember that %s. Run it back.", opponent, g$last))
  sprintf("%s: I remember our last game. Let's see what you've got today.", opponent)
}
cl_notebook_card <- function(p) {
  n <- p$court_notebook %||% list()
  opponents <- head(names(n$grudges %||% list()), 8L)
  div(class="cls-card",
    div(class="cls-kicker", "Coach Notebook"),
    selectInput("cl_style_key", "Accessory (cosmetic)", choices=setNames(names(CL_STYLE), unname(CL_STYLE)),
                selected=cl_style_key(n$style)),
    actionButton("cl_style_apply", "Equip", class="btn"),
    tags$details(tags$summary("Grudge board"),
      if (!length(opponents)) div(class="cls-muted", "Named opponents remember completed games.")
      else lapply(opponents, function(k) {
        g <- n$grudges[[k]]
        div(class="cls-sub", sprintf("%s: %d-%d against you | last game %s", k, g$losses, g$wins, g$last))
      })),
    tags$details(tags$summary("Highlight tapes"),
      if (!length(n$tapes)) div(class="cls-muted", "Finish a game to save a text play-by-play reel.")
      else tagList(
        lapply(n$tapes, function(tape) tags$details(tags$summary(tape$title),
          tags$ol(lapply(tape$plays, function(play) tags$li(play))))),
        downloadButton("cl_tape_download", "Save latest tape"))))
}
cl_notebook_server <- function(input, output, rv, save_game) {
  observeEvent(input$cl_style_apply, {
    p <- rv$player
    req(p, rv$stage %in% c("town", "hub"))
    n <- p$court_notebook %||% list()
    n$style <- cl_style_key(input$cl_style_key)
    p$court_notebook <- n
    rv$player <- p
    save_game(p)
  })
  output$cl_tape_download <- downloadHandler(
    filename = function() "court-legends-highlight-tape.txt",
    content = function(file) {
      tapes <- rv$player$court_notebook$tapes
      if (!length(tapes)) stop("Play one game first.")
      tape <- tapes[[1L]]
      writeLines(c("Court Legends | Highlight Tape", tape$title, "", tape$plays), file, useBytes=TRUE)
    })
}
cl_accessory_chip <- function(p) {
  key <- cl_style_key(p$court_notebook$style)
  if (identical(key, "none")) return(NULL)
  span(class="cls-chip cls-on", CL_STYLE[[key]])
}
