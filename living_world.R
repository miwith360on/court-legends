# ============================================================
# Court Legends  -  Living world, stage 1 (its own module)
#
# The world runs on the player's own clock. The time comes from the
# player's device (the browser's time zone), so it works the same in
# Michigan, on the West Coast or overseas.
#
#   - Day and night: day runs 6 AM to 8 PM, night 8 PM to 6 AM.
#     Night creatures (Glasshog, Zoomander) only come out at night and
#     sleep through the day. Day creatures (Blazehoop, Dunkadon,
#     Swishtail, Rimrattler) sleep at night. Outdoor maps get darker
#     at night.
#   - Gym hours: Blacktop Gym and Riverside Gym open at 8 AM and close
#     at 10 PM, player's local time. The doors stay shut while they're
#     closed, and anyone still inside won't play until morning.
#   - Weather: the sky changes every 3 hours. About 1 block in 5 is
#     rain. Rain closes the outdoor courts (The Cage in Blacktop City
#     and Rookie Town's court), so games there move indoors. Everyone
#     gets the same weather for the same local date and hour, and it
#     doesn't change if you reload.
#
# Nothing is stored in the save: the world is worked out from the
# clock every time, so old saves and export codes load as before.
# If this file is missing or breaks, the world is always daytime,
# always dry, and the gyms never close, like before.
#
# Testing on your laptop (RStudio only, ignored on shinyapps.io):
#   options(cl_test_clock = "23:30")    # pretend it's 11:30 PM
#   options(cl_test_weather = "rain")   # or "clear"
#   options(cl_test_clock = NULL, cl_test_weather = NULL)   # back to real time
# ============================================================

LW_DAY_START     <- 6     # 6 AM: day creatures wake up
LW_NIGHT_START   <- 20    # 8 PM: night creatures come out
LW_GYM_OPEN      <- 8     # 8 AM
LW_GYM_CLOSE     <- 22    # 10 PM
LW_WEATHER_HOURS <- 3     # the sky can change every 3 hours
LW_RAIN_CHANCE   <- 0.2   # about 1 block in 5 is rain

LW_NIGHT_KINDS <- c("Glasshog", "Zoomander")
LW_DAY_KINDS   <- function() setdiff(names(species), LW_NIGHT_KINDS)
LW_GYM_MAPS    <- c("gym", "gym2")
LW_OUTDOORS    <- c("town", "route1", "city", "route2", "riverside")

# ---- The clock ---------------------------------------------------
# rv$tz is the browser's getTimezoneOffset(): minutes behind UTC.
lw_test_opt <- function(name) if (isTRUE(get0("IS_HOSTED", ifnotfound = FALSE))) NULL else getOption(name)

lw_now <- function(rv) {
  tz  <- suppressWarnings(as.numeric(rv$tz %||% 0))
  if (!length(tz) || !is.finite(tz)) tz <- 0
  t   <- as.POSIXlt(as.numeric(Sys.time()) - tz * 60, origin = "1970-01-01", tz = "UTC")
  fake <- lw_test_opt("cl_test_clock")
  if (is.character(fake) && grepl("^[0-9]{1,2}:[0-9]{2}$", fake)) {
    hm <- as.integer(strsplit(fake, ":")[[1]])
    t$hour <- hm[1] %% 24; t$min <- hm[2] %% 60; t$sec <- 0
    t <- as.POSIXlt(as.POSIXct(t), tz = "UTC")
  }
  t
}
lw_hour  <- function(rv) { t <- lw_now(rv); t$hour + t$min / 60 }
lw_clock <- function(rv) {
  t <- lw_now(rv)
  h <- t$hour %% 12; if (h == 0) h <- 12
  sprintf("%d:%02d %s", h, t$min, if (t$hour < 12) "AM" else "PM")
}
lw_hour_label <- function(h) sprintf("%d %s", if (h %% 12 == 0) 12 else h %% 12, if (h < 12) "AM" else "PM")

lw_is_night <- function(rv) { h <- lw_hour(rv); h >= LW_NIGHT_START || h < LW_DAY_START }
lw_gyms_open <- function(rv) { h <- lw_hour(rv); h >= LW_GYM_OPEN && h < LW_GYM_CLOSE }

# ---- Weather -----------------------------------------------------
# A small number scrambler (no set.seed, so battle dice aren't touched).
# Same local date and 3-hour block = same weather, for everyone.
lw_scramble <- function(seed) {
  x <- (seed %% 2147483646) + 1
  for (i in 1:4) x <- (x * 48271) %% 2147483647
  x / 2147483647
}
lw_weather <- function(rv) {
  fake <- lw_test_opt("cl_test_weather")
  if (identical(fake, "rain") || identical(fake, "clear")) return(fake)
  t <- lw_now(rv)
  day   <- floor(as.numeric(as.POSIXct(t)) / 86400)
  block <- t$hour %/% LW_WEATHER_HOURS
  if (lw_scramble(day * 8 + block) < LW_RAIN_CHANCE) "rain" else "clear"
}
lw_raining <- function(rv) identical(lw_weather(rv), "rain")

# ---- Creatures keep real-life hours ------------------------------
lw_awake_kinds <- function(rv) {
  k <- if (lw_is_night(rv)) LW_NIGHT_KINDS else LW_DAY_KINDS()
  k <- intersect(k, names(species))
  if (length(k)) k else names(species)
}
# Which species jumps out of the grass right now
lw_wild_kind <- function(rv) { k <- lw_awake_kinds(rv); k[sample.int(length(k), 1)] }

# Now and then you walk past someone sleeping in the grass
lw_grass_line <- function(rv) {
  if (!(rv$map %in% LW_OUTDOORS) || runif(1) >= 0.04) return(NULL)
  if (lw_is_night(rv)) {
    k <- setdiff(LW_DAY_KINDS(), LW_NIGHT_KINDS); k <- k[sample.int(length(k), 1)]
    sprintf("A %s is curled up asleep in the grass. Day creatures sleep until %s.", k, lw_hour_label(LW_DAY_START))
  } else {
    k <- LW_NIGHT_KINDS[sample.int(length(LW_NIGHT_KINDS), 1)]
    sprintf("A %s is snoring under a bush. Night creatures sleep until %s.", k, lw_hour_label(LW_NIGHT_START))
  }
}

# ---- Gym hours ---------------------------------------------------
# The line when you walk up to a closed gym door (NULL when it's open)
lw_closed_line <- function(rv, to) {
  if (!(to %in% LW_GYM_MAPS) || lw_gyms_open(rv)) return(NULL)
  sprintf("%s is closed. Gym hours are %s to %s, and it's %s now.",
          MAPS[[to]]$name, lw_hour_label(LW_GYM_OPEN), lw_hour_label(LW_GYM_CLOSE), lw_clock(rv))
}
# Still inside when the gym closes: the trainers are packing up
lw_trainer_closed <- function(rv, t) {
  if (!(rv$map %in% LW_GYM_MAPS) || lw_gyms_open(rv)) return(NULL)
  if (!(t %in% MAPS[[rv$map]]$m)) return(NULL)
  sprintf("%s: The gym's closed for the night, coach. Lights come back on at %s.",
          TRAINERS[[t]]$name %||% "Gym staff", lw_hour_label(LW_GYM_OPEN))
}

# ---- Rain on the outdoor courts ----------------------------------
# Is this opponent standing on an outdoor court on the current map?
lw_on_outdoor_court <- function(rv, id, trainer) {
  if (!(rv$map %in% LW_OUTDOORS)) return(FALSE)
  ch <- id %||% (if (identical(trainer, "Rookie Rae")) "N" else NULL)
  if (is.null(ch)) return(FALSE)
  any(vapply(MAPS[[rv$map]]$courts, function(ct) ch %in% (ct$chars %||% character(0)), logical(1)))
}

# Extra lines at the start of a battle
lw_battle_lines <- function(rv, id, trainer) {
  out <- character(0)
  if (lw_raining(rv) && lw_on_outdoor_court(rv, id, trainer))
    out <- c(out, "Rain closed the outdoor court, so this game moves indoors.")
  if (is.null(trainer) && lw_is_night(rv) && rv$map %in% LW_OUTDOORS)
    out <- c(out, "Night out here: only the night creatures are awake.")
  out
}
LW_LOG_PATTERN <- "^(Rain closed the outdoor court|Night out here)"
lw_log_lines <- function(log) unique(rev(grep(LW_LOG_PATTERN, log, value = TRUE)))

# ---- Drawing: night, rain, closed signs --------------------------
lw_sign <- function(x, y, txt, w = 64) {
  sprintf(paste0('<g shape-rendering="auto"><rect x="%g" y="%g" width="%g" height="16" rx="3" fill="#14161c" opacity="0.85"/>',
                 '<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="10" ',
                 'font-family="Segoe UI, sans-serif" font-weight="700" fill="#ffd166">%s</text></g>'),
          x - w / 2, y - 8, w, x, y, txt)
}

lw_map_svg <- function(svg, mk, pos, rv) {
  if (!is.null(shiny::getDefaultReactiveDomain())) shiny::invalidateLater(60000)   # day turns to night while you stand there
  mp <- MAPS[[mk]]; M <- mp$m
  W <- ncol(M) * TS; H <- nrow(M) * TS
  extra <- character(0)
  outdoors <- mk %in% LW_OUTDOORS
  night <- lw_is_night(rv); rain <- lw_raining(rv); open <- lw_gyms_open(rv)

  if (outdoors && night) {
    extra <- c(extra,
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#0a1540" opacity="0.45" pointer-events="none"/>', W, H),
      sprintf('<circle cx="%g" cy="%g" r="34" fill="#ffe9a8" opacity="0.18" shape-rendering="auto" pointer-events="none"/>',
              (pos[2] - 0.5) * TS, (pos[1] - 0.5) * TS))
  }
  if (outdoors && rain) {
    extra <- c(extra,
      '<defs><pattern id="lwrain" width="22" height="30" patternUnits="userSpaceOnUse">',
      '<path d="M14 0 L10 11" stroke="#d6eaff" stroke-width="1.2" opacity="0.5"/>',
      '<animateTransform attributeName="patternTransform" type="translate" from="0 0" to="-4 30" dur="0.6s" repeatCount="indefinite"/>',
      '</pattern></defs>',
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#5a6b80" opacity="0.18" pointer-events="none"/>', W, H),
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="url(#lwrain)" shape-rendering="auto" pointer-events="none"/>', W, H))
    for (ct in mp$courts) {
      if (is.null(ct$chars)) next
      idx <- which(matrix(M %in% ct$chars, nrow = nrow(M)), arr.ind = TRUE)
      if (!nrow(idx)) next
      extra <- c(extra, lw_sign((min(idx[, 2]) - 1 + max(idx[, 2])) / 2 * TS,
                                (min(idx[, 1]) - 1 + max(idx[, 1])) / 2 * TS, "CLOSED: RAIN", 84))
    }
  }
  if (outdoors && !open) {
    for (mk2 in names(mp$exits)) {
      ex <- mp$exits[[mk2]]
      if (is.null(ex$to) || !(ex$to %in% LW_GYM_MAPS)) next
      idx <- which(M == mk2, arr.ind = TRUE)
      if (!nrow(idx)) next
      extra <- c(extra, lw_sign((idx[1, 2] - 0.5) * TS, (idx[1, 1] - 1.5) * TS, "CLOSED"))
    }
  }
  if (mk %in% LW_GYM_MAPS && !open) {
    extra <- c(extra,
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#05070d" opacity="0.55" pointer-events="none"/>', W, H),
      lw_sign(W / 2, H / 2, sprintf("CLOSED UNTIL %s", lw_hour_label(LW_GYM_OPEN)), 130))
  }
  if (!length(extra)) return(svg)
  sub("</svg>$", paste0(paste(extra, collapse = ""), "</svg>"), svg)
}

# ---- The clock and weather bar above the map -----------------------
lw_bar <- function(rv) {
  night <- lw_is_night(rv); rain <- lw_raining(rv); open <- lw_gyms_open(rv)
  icon  <- if (rain) "\u2602\uFE0E" else if (night) "\u263E\uFE0E" else "\u2600\uFE0E"
  sky   <- if (rain && night) "Rainy night" else if (rain) "Rain" else if (night) "Clear night" else "Clear"
  bits  <- c(sprintf("%s %s", icon, lw_clock(rv)), sky,
             if (night) "Night creatures are out" else "Day creatures are out",
             if (open) sprintf("Gyms open until %s", lw_hour_label(LW_GYM_CLOSE))
             else sprintf("Gyms closed until %s", lw_hour_label(LW_GYM_OPEN)),
             if (rain) "Outdoor courts closed")
  div(class = "town-status lw-bar",
      style = sprintf("background:%s;color:#f2e6d0;border-radius:6px;padding:4px 8px;margin-bottom:6px",
                      if (night) "#1d2440" else if (rain) "#3a4656" else "#2f5d3a"),
      paste(bits, collapse = "  |  "))
}

lw_server <- function(input, output, rv) {
  output$lw_bar <- renderUI({
    invalidateLater(30000)
    lw_bar(rv)
  })
}
