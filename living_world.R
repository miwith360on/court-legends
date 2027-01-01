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
#     Swishtail, Rimrattler) sleep at night. Outdoor maps get evenly
#     darker at night, with no light circle around the player. Buildings,
#     lit doors, the signpost, names and people are drawn again on top of
#     the tint so the town stays easy to see on a phone.
#   - Gym hours: Blacktop Gym and Riverside Gym open at 8 AM and close
#     at 10 PM, player's local time. The doors stay shut while they're
#     closed, and anyone still inside won't play until morning.
#   - Weather: with live_weather.R, it's the real sky where the player
#     is (OpenWeather, then Open-Meteo, then dry if both fail). Rain
#     closes the outdoor courts (The Cage in Blacktop City and Rookie
#     Town's court), so games there move indoors. Snow turns the outdoor
#     maps white, closes the outdoor courts too, and sends everyone to
#     the indoor gyms. Without live_weather.R, the old made-up sky: it
#     changes every 3 hours and about 1 block in 5 is rain.
#
#   - Night battles: from 8 PM to 6 AM the battle screen goes dark too.
#     Classic look: a dark navy battle area with a soft spotlight on each
#     creature. Game Boy look: the 4 greens switch to darker night shades
#     (gameboy_battle.R). On a rainy night, light rain streaks fall behind
#     the creatures. With Reduce Motion on, the rain stays still.
#
# Nothing is stored in the save: the world is worked out from the
# clock every time, so old saves and export codes load as before.
# (live_weather.R keeps one thing in the save: where the player wants
# their weather from.)
# If this file is missing or breaks, the world is always daytime,
# always dry, and the gyms never close, like before.
#
# Testing on your laptop (RStudio only, ignored on shinyapps.io):
#   options(cl_test_clock = "23:30")    # pretend it's 11:30 PM
#   options(cl_test_weather = "rain")   # or "snow" or "clear"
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
  if (is.character(fake) && length(fake) == 1 && fake %in% c("rain", "snow", "clear")) return(fake)
  if (exists("lv_weather", mode = "function")) {   # the real sky (live_weather.R); dry if it fails
    w <- tryCatch(lv_weather(rv), error = function(e) "clear")
    return(if (length(w) == 1 && w %in% c("rain", "snow")) w else "clear")
  }
  t <- lw_now(rv)
  day   <- floor(as.numeric(as.POSIXct(t)) / 86400)
  block <- t$hour %/% LW_WEATHER_HOURS
  if (lw_scramble(day * 8 + block) < LW_RAIN_CHANCE) "rain" else "clear"
}
# Rain or snow: the outdoor courts are closed and everyone heads indoors.
# Other modules ask this one (court types, roaming trainers, pickup crews).
lw_raining <- function(rv) lw_weather(rv) %in% c("rain", "snow")
lw_snowing <- function(rv) identical(lw_weather(rv), "snow")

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

# ---- Nobody on a closed court --------------------------------------
# When rain or snow closes an outdoor court, the people who stand on it
# (Rookie Rae, Streetball Sly and Handles Hana at The Cage) head indoors:
# they're taken off the map, and talking to the spot says where they went.
lw_people_chars <- function() unique(c(get0("PERSON_CHARS", ifnotfound = character(0)), names(TRAINERS), names(NPCS)))
lw_court_people <- function(mk) {
  mp <- MAPS[[mk]]
  if (is.null(mp) || !(mk %in% LW_OUTDOORS)) return(character(0))
  ch <- unlist(lapply(mp$courts, function(ct) ct$chars %||% character(0)))
  intersect(ch, lw_people_chars())
}
lw_court_empty <- function(rv, ch) isTRUE(lw_raining(rv)) && ch %in% lw_court_people(rv$map)
lw_court_closed_line <- function(rv, ch) {
  if (!lw_court_empty(rv, ch)) return(NULL)
  who <- if (identical(ch, "N")) "Rookie Rae" else TRAINERS[[ch]]$name %||% NPCS[[ch]]$name %||% "Everyone"
  sprintf("The court's empty. %s headed to the indoor gym until the %s stops.",
          who, if (lw_snowing(rv)) "snow" else "rain")
}
# render_map() draws each person as this exact piece, so it can be taken off
lw_base_person <- function(i, j, jersey) {
  cx <- (j - 0.5) * TS; cy <- (i - 0.5) * TS
  sprintf('<g shape-rendering="auto"><circle cx="%g" cy="%g" r="6" fill="#5b3a29"/><rect x="%g" y="%g" width="14" height="13" rx="3" fill="%s"/></g>',
          cx, cy - 6, cx - 7, cy, jersey)
}
lw_jersey <- function(ch) if (identical(ch, "N")) "#7f77dd" else if (ch %in% names(TRAINERS)) TRAINERS[[ch]]$jersey else NPCS[[ch]]$jersey
lw_remove_people <- function(svg, M, gone) {
  for (ch in gone) {
    idx <- which(M == ch, arr.ind = TRUE)
    if (nrow(idx)) svg <- sub(lw_base_person(idx[1, 1], idx[1, 2], lw_jersey(ch)), "", svg, fixed = TRUE)
  }
  svg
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
  court <- lw_court_closed_line(rv, t)   # rain or snow sent them indoors
  if (!is.null(court)) return(court)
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
    out <- c(out, if (lw_snowing(rv)) "Snow closed the outdoor court, so this game moves indoors."
                  else "Rain closed the outdoor court, so this game moves indoors.")
  if (is.null(trainer) && lw_is_night(rv) && rv$map %in% LW_OUTDOORS)
    out <- c(out, "Night out here: only the night creatures are awake.")
  out
}
LW_LOG_PATTERN <- "^(Rain closed the outdoor court|Snow closed the outdoor court|Night out here)"
lw_log_lines <- function(log) unique(rev(grep(LW_LOG_PATTERN, log, value = TRUE)))

# ---- Drawing: night, rain, closed signs --------------------------
lw_sign <- function(x, y, txt, w = 64) {
  sprintf(paste0('<g shape-rendering="auto"><rect x="%g" y="%g" width="%g" height="16" rx="3" fill="#14161c" opacity="0.85"/>',
                 '<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="10" ',
                 'font-family="Segoe UI, sans-serif" font-weight="700" fill="#ffd166">%s</text></g>'),
          x - w / 2, y - 8, w, x, y, txt)
}

# ---- Night town, made readable ----------------------------------------
# The night tint darkens the whole map, so a few things are drawn again on
# top of it: buildings in moonlit colors, lit doors, the signpost, the
# building and exit names (light text with a dark edge), the people, and
# you (with a thin light outline, no glow circle).
lw_mix <- function(col, to, t) {
  a <- grDevices::col2rgb(col); b <- grDevices::col2rgb(to)
  m <- round(a * (1 - t) + b * t)
  grDevices::rgb(m[1], m[2], m[3], maxColorValue = 255)
}
LW_MOON <- "#2a3466"   # what night colors are pulled toward
LW_SNOW_ROOF <- "#e4ebf3"   # snow on the roofs
LW_SNOW <- "#f2f6fb"        # snow on the ground
LW_SNOW_PATH <- "#d3d9e2"   # plowed paths, a little grey so you can still see them

# Snow on the ground: grass, paths, trees, water and the signpost square get
# snowy colors, tile by tile. Buildings, doors, exits and the people's own
# squares stay as they are; outdoor courts get a light frost.
lw_snow_ground <- function(M, frost = character(0)) {
  out <- character(0)
  rect <- function(i, j, col, op = 1) sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s"%s pointer-events="none"/>',
                                              (j - 1) * TS, (i - 1) * TS, TS, TS, col,
                                              if (op < 1) sprintf(' opacity="%g"', op) else "")
  for (i in seq_len(nrow(M))) for (j in seq_len(ncol(M))) {
    ch <- M[i, j]; x <- (j - 1) * TS; y <- (i - 1) * TS
    out <- c(out,
      if (ch %in% c(".", "P", "f")) rect(i, j, LW_SNOW)
      else if (ch == "g") c(rect(i, j, LW_SNOW),
                            sprintf('<path d="M%g %g l3 -7 l3 7 M%g %g l3 -6 l3 6" fill="none" stroke="#b8c6d6" stroke-width="1.4" shape-rendering="auto" pointer-events="none"/>',
                                    x + 5, y + 22, x + 15, y + 24))
      else if (ch == "#") rect(i, j, LW_SNOW_PATH)
      else if (ch == "T") c(rect(i, j, LW_SNOW),
                            sprintf('<circle cx="%g" cy="%g" r="11" fill="#2f6e4a" shape-rendering="auto" pointer-events="none"/>', x + TS / 2, y + TS / 2),
                            sprintf('<ellipse cx="%g" cy="%g" rx="8" ry="4.5" fill="#ffffff" shape-rendering="auto" pointer-events="none"/>', x + TS / 2, y + TS / 2 - 5))
      else if (ch == "W") c(rect(i, j, "#c9e0f2"),
                            sprintf('<path d="M%g %g l10 -6" stroke="#eef6fd" stroke-width="2" pointer-events="none"/>', x + 6, y + 18))
      else if (ch %in% c("c", "k", frost)) rect(i, j, "#ffffff", 0.35)
      else NULL)
  }
  out
}

# snow = TRUE: snow on every roof, with a strip of the roof's own color at
# the edge. night = FALSE (snow by day): only the roofs are drawn again, so
# the doors and names under them stay as they are.
lw_night_buildings <- function(M, snow = FALSE, night = TRUE) {
  out <- character(0)
  rect <- function(i, j, col) sprintf('<rect x="%d" y="%d" width="%d" height="%d" fill="%s" pointer-events="none"/>',
                                      (j - 1) * TS, (i - 1) * TS, TS, TS, col)
  for (i in seq_len(nrow(M))) for (j in seq_len(ncol(M))) {
    ch <- M[i, j]
    if (night && ch %in% DOORS) {
      b <- buildings[[names(DOORS)[DOORS == ch][1]]]
      out <- c(out, rect(i, j, lw_mix(b$wall %||% "#f2e6d0", LW_MOON, if (night) 0.42 else 0)))
    } else if (ch %in% names(buildings)) {
      b <- buildings[[ch]]
      top <- i == 1 || !(M[i - 1, j] %in% c(ch, b$door))
      if (!night && !top) next
      col <- if (top && snow) LW_SNOW_ROOF else if (top) b$roof else (b$wall %||% "#f2e6d0")
      out <- c(out, rect(i, j, lw_mix(col, LW_MOON, if (night) 0.42 else 0)))
      if (top && snow)   # the roof's own color peeks out under the snow
        out <- c(out, sprintf('<rect x="%d" y="%d" width="%d" height="7" fill="%s" pointer-events="none"/>',
                              (j - 1) * TS, i * TS - 7, TS, lw_mix(b$roof, LW_MOON, if (night) 0.42 else 0)))
      if (night && !top && isTRUE(b$windows))
        out <- c(out, sprintf('<rect x="%g" y="%g" width="10" height="8" fill="#ffd98a" pointer-events="none"/>',
                              (j - 1) * TS + 9, (i - 1) * TS + 8))   # lights on inside
    }
  }
  out
}

lw_night_text <- function(x, y, txt, size = 12) {
  sprintf(paste0('<text x="%g" y="%g" text-anchor="middle" dominant-baseline="central" font-size="%g" ',
                 'font-family="Segoe UI, sans-serif" font-weight="700" fill="#fff7e0" stroke="#14161c" ',
                 'stroke-width="3" stroke-linejoin="round" paint-order="stroke" pointer-events="none">%s</text>'),
          x, y, size, txt)
}

lw_night_person <- function(i, j, jersey, outline = FALSE) {
  cx <- (j - 0.5) * TS; cy <- (i - 0.5) * TS
  ln <- if (outline) ' stroke="#fff7e0" stroke-width="1.6"' else ''
  sprintf(paste0('<g shape-rendering="auto" pointer-events="none"><circle cx="%g" cy="%g" r="6" fill="#7a4f38"%s/>',
                 '<rect x="%g" y="%g" width="14" height="13" rx="3" fill="%s"%s/></g>'),
          cx, cy - 6, ln, cx - 7, cy, jersey, ln)
}

# day = TRUE (snow by day): only the signpost and the people are drawn
# again, since the snow covers the ground they stand on.
lw_night_top <- function(mp, M, pos, mk, rv, day = FALSE, gone = character(0)) {
  out <- character(0)
  x0 <- function(j) (j - 1) * TS
  y0 <- function(i) (i - 1) * TS
  # Lit doors
  for (ch in if (day) character(0) else DOORS) {
    idx <- which(M == ch, arr.ind = TRUE)
    for (k in seq_len(nrow(idx))) {
      i <- idx[k, 1]; j <- idx[k, 2]
      out <- c(out, sprintf('<rect x="%g" y="%g" width="%g" height="%g" fill="#f2b84b" stroke="#4a2f1d" stroke-width="2" pointer-events="none"/>',
                            x0(j) + 7, y0(i) + 6, TS - 14, TS - 6))
    }
  }
  # The signpost
  idx <- which(M == "P", arr.ind = TRUE)
  for (k in seq_len(nrow(idx))) {
    i <- idx[k, 1]; j <- idx[k, 2]
    out <- c(out,
      sprintf('<rect x="%g" y="%g" width="4" height="12" fill="#a77b4f" pointer-events="none"/>', x0(j) + TS / 2 - 2, y0(i) + TS - 13),
      sprintf('<rect x="%g" y="%g" width="%g" height="%g" rx="2" fill="#e8c547" stroke="#4a2f1d" stroke-width="2" pointer-events="none"/>',
              x0(j) + 3, y0(i) + 4, TS - 6, TS - 16),
      sprintf('<path d="M%g %g H%g M%g %g H%g" stroke="#4a2f1d" stroke-width="1.5" pointer-events="none"/>',
              x0(j) + 8, y0(i) + 9, x0(j) + TS - 8, x0(j) + 8, y0(i) + 13, x0(j) + TS - 8))
  }
  # Building names
  for (b in if (day) character(0) else names(buildings)) {
    if (is.null(buildings[[b]]$label)) next
    idx <- which(M == b | M == (buildings[[b]]$door %||% "~"), arr.ind = TRUE)
    if (!nrow(idx)) next
    out <- c(out, lw_night_text((min(idx[, 2]) - 1 + max(idx[, 2])) / 2 * TS, (min(idx[, 1]) + 0.5) * TS,
                                buildings[[b]]$label))
  }
  # Exit names (Route 1 and so on)
  for (s in if (day) character(0) else names(mp$signs)) {
    idx <- which(M == s, arr.ind = TRUE)
    if (!nrow(idx)) next
    out <- c(out, lw_night_text((min(idx[, 2]) - 1 + max(idx[, 2])) / 2 * TS, (idx[1, 1] - 0.5) * TS,
                                mp$signs[[s]], 11))
  }
  # People on the map, then the roaming crew (roaming_trainers.R draws them)
  for (ch in setdiff(PERSON_CHARS, gone)) {   # not the ones the weather sent indoors
    idx <- which(M == ch, arr.ind = TRUE)
    if (!nrow(idx)) next
    out <- c(out, lw_night_person(idx[1, 1], idx[1, 2], lw_jersey(ch)))
  }
  if (exists("rt_map_svg", mode = "function")) {
    crew <- tryCatch(rt_map_svg("</svg>", mk, rv), error = function(e) "</svg>")
    out <- c(out, sub("</svg>$", "", crew))
  }
  # You: bright red jersey with a thin light outline, last so you're on top
  c(out, lw_night_person(pos[1], pos[2], "#ff4d4a", outline = TRUE))
}

lw_map_svg <- function(svg, mk, pos, rv) {
  if (!is.null(shiny::getDefaultReactiveDomain())) shiny::invalidateLater(60000)   # day turns to night while you stand there
  mp <- MAPS[[mk]]; M <- mp$m
  W <- ncol(M) * TS; H <- nrow(M) * TS
  extra <- character(0); signs <- character(0)   # signs go on top of everything
  outdoors <- mk %in% LW_OUTDOORS
  night <- lw_is_night(rv); open <- lw_gyms_open(rv)
  sky <- lw_weather(rv); rain <- identical(sky, "rain"); snow <- identical(sky, "snow")
  gone <- if (outdoors && (rain || snow)) lw_court_people(mk) else character(0)
  svg <- lw_remove_people(svg, M, gone)   # nobody stands on a closed court

  if (outdoors && snow) {
    # Snow: snowy ground, trees and water, then the buildings again with
    # snow on the roofs. At night the tint goes on top, so the snow turns
    # moonlit blue.
    extra <- c(extra, lw_snow_ground(M, frost = gone),
      if (!night) lw_night_buildings(M, snow = TRUE, night = FALSE))
  }
  if (outdoors && night) {
    # Night: a softer blue multiply tint plus a light navy layer, so it
    # still feels like night but the map stays readable on a phone.
    # No light follows the player.
    extra <- c(extra,
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#6f80c8" style="mix-blend-mode:multiply" pointer-events="none"/>', W, H),
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#040a24" opacity="0.15" pointer-events="none"/>', W, H),
      lw_night_buildings(M, snow = snow))   # buildings drawn again on top, moonlit
  }
  if (outdoors && rain) {
    extra <- c(extra,
      # Thin, light streaks, spaced out so they don't bury the map
      '<defs><pattern id="lwrain" width="30" height="42" patternUnits="userSpaceOnUse">',
      '<path d="M18 0 L15 9" stroke="#d6eaff" stroke-width="0.8" opacity="0.4"/>',
      '<animateTransform attributeName="patternTransform" type="translate" from="0 0" to="-3 42" dur="0.7s" repeatCount="indefinite"/>',
      '</pattern></defs>',
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="#5a6b80" opacity="0.08" pointer-events="none"/>', W, H),
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="url(#lwrain)" shape-rendering="auto" pointer-events="none"/>', W, H))
  }
  if (outdoors && snow) {
    extra <- c(extra,
      # Slow flakes, spaced out so they don't bury the map
      '<defs><pattern id="lwsnow" width="46" height="46" patternUnits="userSpaceOnUse">',
      '<circle cx="8" cy="6" r="1.6" fill="#ffffff" opacity="0.9"/>',
      '<circle cx="31" cy="21" r="1.2" fill="#ffffff" opacity="0.8"/>',
      '<circle cx="17" cy="37" r="1.4" fill="#ffffff" opacity="0.85"/>',
      '<animateTransform attributeName="patternTransform" type="translate" from="0 0" to="-6 46" dur="3.2s" repeatCount="indefinite"/>',
      '</pattern></defs>',
      sprintf('<rect x="0" y="0" width="%d" height="%d" fill="url(#lwsnow)" shape-rendering="auto" pointer-events="none"/>', W, H))
  }
  if (outdoors && (rain || snow)) {
    for (ct in mp$courts) {
      if (is.null(ct$chars)) next
      idx <- which(matrix(M %in% ct$chars, nrow = nrow(M)), arr.ind = TRUE)
      if (!nrow(idx)) next
      signs <- c(signs, lw_sign((min(idx[, 2]) - 1 + max(idx[, 2])) / 2 * TS,
                                (min(idx[, 1]) - 1 + max(idx[, 1])) / 2 * TS,
                                if (snow) "CLOSED: SNOW" else "CLOSED: RAIN", 84))
    }
  }
  if (outdoors && (night || snow)) {
    # Readable top layer, drawn over the tint, the rain and the snow: lit
    # doors, the signpost, name labels, the people and you.
    extra <- c(extra, lw_night_top(mp, M, pos, mk, rv, day = !night, gone = gone))
  }
  extra <- c(extra, signs)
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
  night <- lw_is_night(rv); open <- lw_gyms_open(rv)
  wx <- lw_weather(rv); snow <- identical(wx, "snow"); rain <- wx %in% c("rain", "snow")
  icon  <- if (snow) "\u2744\uFE0E" else if (rain) "\u2602\uFE0E" else if (night) "\u263E\uFE0E" else "\u2600\uFE0E"
  sky   <- if (snow && night) "Snowy night" else if (snow) "Snow"
           else if (rain && night) "Rainy night" else if (rain) "Rain" else if (night) "Clear night" else "Clear"
  bits  <- c(sprintf("%s %s", icon, lw_clock(rv)), sky,
             if (night) "Night creatures are out" else "Day creatures are out",
             if (open) sprintf("Gyms open until %s", lw_hour_label(LW_GYM_CLOSE))
             else sprintf("Gyms closed until %s", lw_hour_label(LW_GYM_OPEN)),
             if (snow) "Outdoor courts closed, everyone's at the gyms" else if (rain) "Outdoor courts closed")
  live <- if (exists("lv_bar_bits", mode = "function")) tryCatch(lv_bar_bits(rv), error = function(e) NULL)   # live_weather.R
  div(class = "town-status lw-bar",
      style = sprintf("background:%s;color:#f2e6d0;border-radius:6px;padding:4px 8px;margin-bottom:6px",
                      if (night) "#1d2440" else if (snow) "#55657a" else if (rain) "#3a4656" else "#2f5d3a"),
      paste(bits, collapse = "  |  "), live)
}

# ---- Night battles ----------------------------------------------------
# From 8 PM to 6 AM, battles (1v1 and 2v2) go dark. The look comes from a
# small <style> block that only exists while a battle is on screen at night,
# so the day look is never touched.
LW_BATTLE_STAGES <- c("battle", "duo")

# A tile of two short rain streaks, as an SVG background image
lw_rain_tile <- function(color, opacity) {
  svg <- sprintf(paste0(
    "<svg xmlns='http://www.w3.org/2000/svg' width='24' height='40'>",
    "<g stroke='%s' stroke-opacity='%s' stroke-width='1.3' stroke-linecap='round'>",
    "<path d='M17 1 L13 14'/><path d='M6 21 L2 34'/></g></svg>"), color, opacity)
  svg <- gsub("#", "%23", svg, fixed = TRUE)
  svg <- gsub("<", "%3C", svg, fixed = TRUE)
  svg <- gsub(">", "%3E", svg, fixed = TRUE)
  sprintf("url(\"data:image/svg+xml,%s\")", svg)
}

# Rain falling behind everything inside `sel`. The tile is 24x40, and each
# loop moves it one tile left and two down, so it never jumps.
lw_rain_css <- function(sel, color, opacity, base = NULL) {
  paste0(
    sel, " { background-image: ", lw_rain_tile(color, opacity), ";",
    " background-size: 24px 40px; background-repeat: repeat;",
    " animation: lw-rain 1.1s linear infinite; }\n",
    "@keyframes lw-rain { from { background-position: 0 0; } to { background-position: -24px 80px; } }\n",
    "@media (prefers-reduced-motion: reduce) { ", sel, " { animation: none !important; } }\n")
}

# Snow falling behind everything inside `sel`: slow flakes, same tile trick
# as the rain (one tile left and one down per loop, so it never jumps).
lw_snow_tile <- function(color, opacity) {
  svg <- sprintf(paste0(
    "<svg xmlns='http://www.w3.org/2000/svg' width='40' height='40'>",
    "<g fill='%s' fill-opacity='%s'><circle cx='7' cy='6' r='1.8'/><circle cx='27' cy='19' r='1.4'/>",
    "<circle cx='15' cy='33' r='1.6'/></g></svg>"), color, opacity)
  svg <- gsub("#", "%23", svg, fixed = TRUE)
  svg <- gsub("<", "%3C", svg, fixed = TRUE)
  svg <- gsub(">", "%3E", svg, fixed = TRUE)
  sprintf("url(\"data:image/svg+xml,%s\")", svg)
}
lw_snow_css <- function(sel, color, opacity) {
  paste0(
    sel, " { background-image: ", lw_snow_tile(color, opacity), ";",
    " background-size: 40px 40px; background-repeat: repeat;",
    " animation: lw-snow 4s linear infinite; }\n",
    "@keyframes lw-snow { from { background-position: 0 0; } to { background-position: -40px 40px; } }\n",
    "@media (prefers-reduced-motion: reduce) { ", sel, " { animation: none !important; } }\n")
}

# Classic look at night: the battle area turns dark navy, and each creature
# card sits in a soft, warm spotlight. Text colors stay as they are; they all
# read clearly on the navy.
LW_NIGHT_CLASSIC_CSS <- "
#screen { background-color: #0b1330; border-radius: 14px; padding: 10px 12px 12px;
  box-shadow: inset 0 0 70px rgba(0, 0, 0, 0.5); }
#screen .bcard { background: radial-gradient(ellipse 85% 75% at 50% 0%, rgba(255, 233, 168, 0.16),
  rgba(255, 233, 168, 0) 72%), #121a38;
  box-shadow: 0 0 22px rgba(255, 233, 168, 0.18), 0 10px 18px rgba(0, 0, 0, 0.35); }
#screen .bcard.has-ball { box-shadow: 0 0 0 2px #ffd16655, 0 0 28px rgba(255, 233, 168, 0.30),
  0 10px 18px rgba(0, 0, 0, 0.35); }
#screen .bcard .bar { background: #26304f; }
#screen .log { background: #151d3a; }
"

# The CSS for the battle on screen right now, or NULL (daytime, not in a
# battle, or nothing to change)
lw_battle_sky_css <- function(rv) {
  if (!isTRUE((rv$stage %||% "") %in% LW_BATTLE_STAGES)) return(NULL)
  if (!isTRUE(lw_is_night(rv))) return(NULL)
  wx <- lw_weather(rv); rain <- identical(wx, "rain"); snow <- identical(wx, "snow")
  gameboy <- isTRUE(get0("GB_ON", ifnotfound = FALSE)) &&
    exists("gb_on", mode = "function") && exists("gb_night_css", mode = "function") &&
    isTRUE(tryCatch(gb_on(rv), error = function(e) FALSE))
  if (gameboy) return(paste0(gb_night_css(rain),   # gameboy_battle.R
                             if (snow) lw_snow_css("html body .gb-screen .gb-field", "#e8f6d4", 0.7)))
  paste0(LW_NIGHT_CLASSIC_CSS,
         if (rain) lw_rain_css("#screen", "#c8dcff", 0.32),
         if (snow) lw_snow_css("#screen", "#ffffff", 0.75))
}

lw_server <- function(input, output, rv) {
  output$lw_bar <- renderUI({
    invalidateLater(30000)
    lw_bar(rv)
  })

  # Night battles: one empty slot at the top of the page holds the night
  # style while a battle is on. It only changes when the sky or the screen
  # does (checked every minute), so the rain doesn't restart.
  tryCatch(insertUI("body", "afterBegin", uiOutput("lw_sky"), immediate = TRUE),
           error = function(e) NULL)
  sky <- reactiveVal(NULL)
  observe({
    invalidateLater(60000)
    css <- tryCatch(lw_battle_sky_css(rv), error = function(e) NULL)
    if (!identical(css, isolate(sky()))) sky(css)
  })
  output$lw_sky <- renderUI({
    css <- sky()
    if (is.null(css)) NULL else tags$style(id = "lw-night-style", HTML(css))
  })
  outputOptions(output, "lw_sky", suspendWhenHidden = FALSE)
}
