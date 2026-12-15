# Tests for stats.R. Run from the game folder:  Rscript tests/test_stats.R
suppressPackageStartupMessages({ library(shiny); library(testthat) })

game_dir <- normalizePath(if (file.exists("stats.R")) "." else "..")
html <- function(x) as.character(htmltools::renderTags(x)$html)

# ---- 1. On its own, with the game's objects missing ----------------------
local({
  e <- new.env()
  sys.source(file.path(game_dir, "stats.R"), envir = e)
  test_that("no creature yet shows a friendly message", {
    expect_match(html(e$stats_panel(NULL)), "Pick your first creature")
  })
  test_that("a bare save with missing fields still renders", {
    p <- list(name = "Mysteryhoop", level = 2)
    out <- html(e$stats_panel(p))
    expect_match(out, "Mysteryhoop")
    expect_match(out, "0-0")
    expect_match(out, "No games")
    expect_false(grepl("Rivals", out))
  })
})

# ---- 2. Inside the real game (v1.0 in this repo) -------------------------
app_env <- new.env()
src <- readLines(file.path(game_dir, "app.R"))
src <- src[!grepl("^shinyApp\\(ui, server\\)", src)]
eval(parse(text = src), envir = app_env)
sys.source(file.path(game_dir, "stats.R"), envir = app_env)

mk <- function(...) {
  p <- app_env$new_creature("Blazehoop")
  mods <- list(...)
  for (n in names(mods)) p[[n]] <- mods[[n]]
  p
}

test_that("header shows level, OVR, record, win rate, coins and XP", {
  p <- mk(level = 4, xp = 120, wins = 7, losses = 3, coins = 250)
  out <- html(app_env$stats_panel(p))
  expect_match(out, "Blazehoop")
  expect_match(out, "7-3")
  expect_match(out, "Record \\(70%\\)")
  expect_match(out, ">250<")
  expect_match(out, sprintf("120 / %d", app_env$xp_needed(4)))
  expect_match(out, sprintf(">%d<", app_env$ovr(p)))
})

test_that("attributes show growth since the start and gear bonus", {
  p <- mk(shooting = 97, gear = c("sleeve"), badges = "Shooting Badge")
  out <- html(app_env$stats_panel(p))
  expect_match(out, "\\+12 since you started")        # 97 - 85
  expect_match(out, "\\+5 from gear and badges")      # sleeve +3, badge +2
  expect_match(out, "Shooter Sleeve")
  expect_match(out, sprintf("practice 0 / %d to next \\+1", app_env$train_need(97)))
})

test_that("badges and trainers count against the real game totals", {
  p <- mk(badges = "Shooting Badge", beaten = c("1", "2", "X"))
  out <- html(app_env$stats_panel(p))
  expect_match(out, "1 / 2")
  expect_match(out, sprintf("3 / %d", length(app_env$TRAINERS)))
  expect_match(out, "cls-chip cls-on\">Shooting Badge")
  expect_match(out, "cls-chip cls-off\">Speed Badge")
})

test_that("signature move shows locked or unlocked", {
  expect_match(html(app_env$stats_panel(mk(level = 1))), "unlocks at Lv 3")
  expect_match(html(app_env$stats_panel(mk(level = 5))), "Deep Three.*unlocked")
})

test_that("squad lists the bench with level and OVR", {
  b <- app_env$to_recruit(app_env$make_cpu(3, "Glasshog"))
  out <- html(app_env$stats_panel(mk(bench = list(b))))
  expect_match(out, "Squad \\(2 / 6\\)")
  expect_match(out, "Glasshog")
  expect_match(out, "Active")
})

test_that("rivals show when the save has them, in different shapes", {
  r1 <- list(name = "Big Shot Bo", level = 6, your_wins = 2, your_losses = 1, mood = "Holding a grudge")
  out <- html(app_env$stats_panel(mk(rivals = list(r1))))
  expect_match(out, "Rivals \\(1\\)")
  expect_match(out, "Big Shot Bo")
  expect_match(out, "You&#39;re 2-1 vs them|You're 2-1 vs them")
  expect_match(out, "Holding a grudge")
  # named list, rival's own wins/losses
  out2 <- html(app_env$stats_panel(mk(rivals = list(Sly = list(wins = 3, losses = 4)))))
  expect_match(out2, "Sly")
  expect_match(out2, "4-3 vs them")
  # a data frame
  out3 <- html(app_env$stats_panel(mk(rivals = data.frame(name = c("A", "B"), level = c(2, 3)))))
  expect_match(out3, "Rivals \\(2\\)")
  # junk doesn't crash
  expect_silent(html(app_env$stats_panel(mk(rivals = list("oops", 5)))))
})

# ---- 3. Wired into the running game --------------------------------------
test_that("the button opens the screen and it follows the live save", {
  lines <- readLines(file.path(game_dir, "app.R"))
  lines <- sub("^library\\(shiny\\)$", "library(shiny)\nsource(\"stats.R\")", lines)
  lines <- sub('actionButton("find", "Quick battle"),',
               'actionButton("find", "Quick battle"), stats_button(),', lines, fixed = TRUE)
  i <- grep("^  say <- function\\(text, action = NULL\\) \\{", lines)
  lines[i] <- paste0("  stats_server(input, output, function() rv$player)\n", lines[i])
  d <- tempfile("cl_app_"); dir.create(d)
  writeLines(lines, file.path(d, "app.R"))
  file.copy(file.path(game_dir, "stats.R"), d)
  old <- setwd(d); on.exit(setwd(old))
  app <- shinyAppDir(d)
  testServer(app, {
    session$setInputs(pick = "Swishtail", start = 1)
    session$setInputs(cl_stats_open = 1)
    out <- output$cl_stats_body$html
    expect_match(out, "Swishtail")
    expect_match(out, "0-0")
    p <- rv$player; p$wins <- 5; p$losses <- 1; rv$player <- p
    session$flushReact()
    expect_match(output$cl_stats_body$html, "5-1")
  })
})

cat("All stats tests finished.\n")
