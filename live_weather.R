# ============================================================
# Court Legends  -  Live weather (its own module)
#
# The sky in the game is the real sky where the player is.
#
#   - Where: the game asks each player once. "Use my location" asks the
#     phone or browser for permission. If they say no, or it fails, they
#     can type a city or ZIP code instead. "Not now" uses the default
#     city below. The choice is kept in the save (in the player's own
#     browser), so the game doesn't ask on every visit. The "Change"
#     link on the weather bar above the map opens the same box again.
#   - Privacy: the browser rounds the location to 2 decimals (about a
#     kilometer) before it leaves the phone. Only that rough spot goes to
#     the weather service. The server keeps it in this session's memory
#     and never writes it down. "Use my location" saves only the choice,
#     not the spot. A typed city is kept in the save by name (with the
#     city's own rough spot), on the player's side.
#   - Which service: OpenWeather first, with the key from the
#     OPENWEATHER_API_KEY environment variable (never in this file or
#     the repo). If there's no key, or OpenWeather fails, Open-Meteo
#     (free, no key). If both fail, the sky is dry.
#   - What it does: real rain (drizzle, showers, storms) closes the
#     outdoor courts like before. Real snow (snow, sleet, flurries) turns
#     the outdoor maps white, closes the outdoor courts, and sends
#     everyone to the indoor gyms (living_world.R draws it).
#   - How often: the forecast is kept for 30 minutes per player, so the
#     weather service gets about 2 calls an hour per player at most. A
#     failed call waits 10 minutes before trying again.
#
# Setting the key for shinyapps.io: put a file named .Renviron next to
# app.R on the laptop with one line,
#     OPENWEATHER_API_KEY=your_key_here
# and deploy as usual. The .gitignore keeps .Renviron out of GitHub.
#
# Testing on your laptop (RStudio only, ignored on shinyapps.io):
#   options(cl_test_weather = "snow")   # or "rain" or "clear"
#   options(cl_test_weather = NULL)     # back to the real sky
#
# If this file is missing or breaks, living_world.R goes back to its own
# made-up rain, like before.
# ============================================================

LV_REFRESH_MIN <- 30     # keep a forecast this long
LV_RETRY_MIN   <- 10     # after a failed call, wait this long
LV_TIMEOUT_SEC <- 5      # give up on a slow weather service
LV_KEY_VAR     <- "OPENWEATHER_API_KEY"
# "Not now" and the fallback when the browser won't share: Claude's pick
LV_DEFAULT     <- list(name = "Detroit, Michigan", lat = 42.33, lon = -83.05)

lv_key <- function() { k <- Sys.getenv(LV_KEY_VAR, ""); if (nzchar(k)) k else NULL }
lv_round <- function(x) round(as.numeric(x), 2)
lv_ok_spot <- function(lat, lon) {
  lat <- suppressWarnings(as.numeric(lat)); lon <- suppressWarnings(as.numeric(lon))
  length(lat) == 1 && length(lon) == 1 && is.finite(lat) && is.finite(lon) &&
    abs(lat) <= 90 && abs(lon) <= 180
}

# ---- Asking a weather service ------------------------------------
# Reads a web address and returns the JSON as a list, or NULL. Never
# prints the error: OpenWeather's address holds the key.
lv_get_json <- function(u) {
  old <- options(timeout = LV_TIMEOUT_SEC); on.exit(options(old), add = TRUE)
  tryCatch({
    con <- url(u, method = "libcurl")
    on.exit(try(close(con), silent = TRUE), add = TRUE)
    txt <- suppressWarnings(paste(readLines(con, warn = FALSE, encoding = "UTF-8"), collapse = ""))
    jsonlite::fromJSON(txt, simplifyVector = FALSE)
  }, error = function(e) NULL, warning = function(w) NULL)
}

# OpenWeather condition ids: 2xx storms, 3xx drizzle, 5xx rain, 6xx snow,
# 7xx haze and fog, 800 clear, 80x clouds
lv_kind_ow <- function(id) {
  id <- suppressWarnings(as.integer(id))
  if (!length(id) || is.na(id)) return(NULL)
  if (id >= 600 && id < 700) "snow" else if (id >= 200 && id < 600) "rain" else "clear"
}
# Open-Meteo (WMO) weather codes
lv_kind_om <- function(code) {
  code <- suppressWarnings(as.integer(code))
  if (!length(code) || is.na(code)) return(NULL)
  if (code %in% c(71:77, 85:86)) "snow"
  else if (code %in% c(51:67, 80:82, 95:99)) "rain"
  else "clear"
}
lv_desc_om <- function(code) {
  code <- as.integer(code)
  if (code == 0) "clear sky" else if (code %in% 1:3) "clouds" else if (code %in% c(45, 48)) "fog"
  else if (code %in% 51:57) "drizzle" else if (code %in% 61:67) "rain" else if (code %in% 71:77) "snow"
  else if (code %in% 80:82) "rain showers" else if (code %in% 85:86) "snow showers"
  else if (code %in% 95:99) "thunderstorm" else "clouds"
}

lv_fetch_ow <- function(lat, lon, key, get = lv_get_json) {
  if (is.null(key)) return(NULL)
  j <- get(sprintf("https://api.openweathermap.org/data/2.5/weather?lat=%.2f&lon=%.2f&appid=%s",
                   lat, lon, utils::URLencode(key, reserved = TRUE)))
  w <- tryCatch(j$weather[[1]], error = function(e) NULL)
  kind <- lv_kind_ow(w$id)
  if (is.null(kind)) return(NULL)
  list(kind = kind, desc = as.character(w$description %||% kind)[1], source = "OpenWeather")
}
lv_fetch_om <- function(lat, lon, get = lv_get_json) {
  j <- get(sprintf("https://api.open-meteo.com/v1/forecast?latitude=%.2f&longitude=%.2f&current=weather_code",
                   lat, lon))
  code <- tryCatch(j$current$weather_code, error = function(e) NULL)
  kind <- lv_kind_om(code)
  if (is.null(kind)) return(NULL)
  list(kind = kind, desc = lv_desc_om(code), source = "Open-Meteo")
}

# The sky at a spot: OpenWeather, then Open-Meteo, then NULL (dry)
lv_fetch <- function(lat, lon, key = lv_key(), get = lv_get_json) {
  if (!lv_ok_spot(lat, lon)) return(NULL)
  lat <- lv_round(lat); lon <- lv_round(lon)
  tryCatch(lv_fetch_ow(lat, lon, key, get), error = function(e) NULL) %||%
    tryCatch(lv_fetch_om(lat, lon, get), error = function(e) NULL)
}

# ---- Finding a typed city or ZIP code ----------------------------
# "Troy, MI", "Paris, France", "48083" or "SW1A 1AA". Open-Meteo's place
# search first (no key); a US ZIP falls back to OpenWeather's ZIP lookup.
lv_parts <- function(q) {
  p <- trimws(strsplit(q, ",", fixed = TRUE)[[1]])
  p[nzchar(p)]
}
lv_find_place <- function(q, key = lv_key(), get = lv_get_json) {
  q <- trimws(substr(as.character(q %||% "")[1], 1, 60))
  if (nchar(q) < 2) return(NULL)
  parts <- lv_parts(q)
  if (!length(parts)) return(NULL)
  more <- tolower(parts[-1])
  st <- match(toupper(parts[-1]), datasets::state.abb)             # "MI" means Michigan
  more <- unique(c(more, tolower(datasets::state.name[st[!is.na(st)]])))
  zip <- grepl("^[0-9]{5}(-[0-9]{4})?$", parts[1])
  j <- get(sprintf("https://geocoding-api.open-meteo.com/v1/search?name=%s&count=10&language=en&format=json",
                   utils::URLencode(if (zip) substr(parts[1], 1, 5) else parts[1], reserved = TRUE)))
  res <- tryCatch(j$results, error = function(e) NULL)
  if (zip && length(res)) {                                          # ZIPs: US places only
    us <- vapply(res, function(r) identical(r$country_code, "US"), logical(1))
    res <- res[us]
  }
  if (length(res)) {
    score <- vapply(res, function(r) {
      have <- tolower(c(r$admin1 %||% "", r$country %||% "", r$country_code %||% ""))
      sum(more %in% have)
    }, numeric(1))
    if (length(more) && max(score) == 0 && !zip) res <- list()        # "Troy, Ohio" shouldn't land in Troy, NY
    else {
      r <- res[[which.max(score)]]
      if (lv_ok_spot(r$latitude, r$longitude))
        return(list(name = paste(c(r$name, r$admin1 %||% r$country), collapse = ", "),
                    lat = lv_round(r$latitude), lon = lv_round(r$longitude)))
    }
  }
  if (zip && !is.null(key)) {                                         # backup for US ZIP codes
    z <- get(sprintf("https://api.openweathermap.org/geo/1.0/zip?zip=%s,US&appid=%s",
                     substr(parts[1], 1, 5), utils::URLencode(key, reserved = TRUE)))
    if (!is.null(z) && lv_ok_spot(z$lat, z$lon))
      return(list(name = paste(z$name %||% parts[1], substr(parts[1], 1, 5)), lat = lv_round(z$lat), lon = lv_round(z$lon)))
  }
  NULL
}

# ---- What living_world.R asks ------------------------------------
# "rain", "snow" or "clear". Until the first answer comes back, dry.
lv_weather <- function(rv) {
  w <- tryCatch(rv$lv_now, error = function(e) shiny::isolate(rv$lv_now))
  k <- w$kind %||% "clear"
  if (k %in% c("rain", "snow")) k else "clear"
}

# Where the weather bar says the sky comes from
lv_bar_bits <- function(rv) {
  loc <- tryCatch(rv$lv_loc, error = function(e) NULL)
  w   <- tryCatch(rv$lv_now, error = function(e) NULL)
  txt <- if (is.null(loc)) "Real weather: finding you"
         else if (is.null(w) || is.null(w$source)) sprintf("Real weather in %s: no reading, so it's dry", loc$name)
         else sprintf("Real weather in %s: %s", loc$name, w$desc)
  if (isTRUE(loc$off)) txt <- paste(txt, "(location is off)")
  fake <- if (exists("lw_test_opt", mode = "function")) lw_test_opt("cl_test_weather")
  if (is.character(fake) && length(fake) == 1 && fake %in% c("rain", "snow", "clear"))
    txt <- sprintf("Test weather: %s (laptop only)", fake)
  tagList("  |  ", txt, " ",
          actionLink("lv_change", "Change", style = "color:#ffd166;font-weight:700"))
}

# ---- The ask ------------------------------------------------------
LV_JS <- "
window.clLvAsk = function(why) {
  var send = function(v) { v.why = why; v.n = Date.now(); Shiny.setInputValue('lv_geo', v, {priority: 'event'}); };
  if (!navigator.geolocation) { send({ok: false, err: 'none'}); return; }
  navigator.geolocation.getCurrentPosition(function(p) {
    send({ok: true, lat: Math.round(p.coords.latitude * 100) / 100, lon: Math.round(p.coords.longitude * 100) / 100});
  }, function(e) { send({ok: false, err: e.code}); },
  {enableHighAccuracy: false, timeout: 12000, maximumAge: 1800000});
};
Shiny.addCustomMessageHandler('lv_ask', function(m) { window.clLvAsk(m.why); });
"

lv_modal <- function(msg = NULL) {
  modalDialog(
    title = "Real weather",
    p("Court Legends uses the real weather where you are. Rain closes the outdoor courts,",
      "and snow covers the maps and sends everyone to the indoor gyms."),
    p("For an accurate reading, the game needs your rough area. Your phone or browser asks first.",
      "Only a rough spot (about a kilometer) goes to the weather service. The game never keeps your exact spot;",
      "if you type a city, only that city is kept in your save."),
    actionButton("lv_use_gps", "Use my location", class = "btn-primary"),
    tags$hr(),
    # Typing here must not walk the player (the arrow and WASD keys listen on the page)
    div(onkeydown = "event.stopPropagation(); if (event.key === 'Enter') { event.preventDefault(); document.getElementById('lv_find').click(); }",
        textInput("lv_city", "Or type your city or ZIP code", placeholder = "Chicago, IL  or  60601")),
    actionButton("lv_find", "Use this place"),
    div(style = "margin-top:8px;color:#b5452b;font-weight:600", msg %||% ""),
    footer = actionButton("lv_skip", sprintf("Not now (use %s)", LV_DEFAULT$name)),
    easyClose = FALSE)
}

lv_server <- function(input, output, rv, session = shiny::getDefaultReactiveDomain()) {
  tryCatch(insertUI("head", "beforeEnd", tags$script(HTML(LV_JS)), immediate = TRUE),
           error = function(e) NULL)
  asked <- FALSE       # asked this visit already
  gps_tried <- FALSE   # a saved "use my location" was retried this visit
  cache <- new.env()   # this session's forecast, never shared or written down

  # The player's choice, kept with the coach's stuff in the save
  choice <- function() { p <- rv$player; if (is.null(p)) NULL else p$weather }
  keep <- function(w) {
    p <- isolate(rv$player); if (is.null(p)) return()
    p$weather <- w; rv$player <- p
    tryCatch(save_game(p), error = function(e) NULL)
  }
  use_spot <- function(name, lat, lon, off = FALSE) {
    rv$lv_loc <- list(name = name, lat = lv_round(lat), lon = lv_round(lon), off = off)
  }
  use_default <- function(off = FALSE) use_spot(LV_DEFAULT$name, LV_DEFAULT$lat, LV_DEFAULT$lon, off)

  # On the map with a creature: use the saved choice, or ask once
  observe({
    if (!identical(rv$stage, "town") || is.null(rv$player)) return()
    w <- choice()
    isolate({
      if (is.null(w)) {
        if (!asked) { asked <<- TRUE; showModal(lv_modal()) }
        if (is.null(rv$lv_loc)) use_default()
      } else if (identical(w$mode, "gps")) {
        if (!gps_tried) {
          gps_tried <<- TRUE
          if (is.null(rv$lv_loc)) use_default()        # dry Detroit sky until the browser answers
          session$sendCustomMessage("lv_ask", list(why = "saved"))
        }
      } else if (identical(w$mode, "city") && lv_ok_spot(w$lat, w$lon)) {
        if (!identical(rv$lv_loc$name, w$name)) use_spot(w$name, w$lat, w$lon)
      } else if (is.null(rv$lv_loc) || !identical(rv$lv_loc$name, LV_DEFAULT$name)) use_default()
    })
  })

  observeEvent(input$lv_change, showModal(lv_modal()))
  observeEvent(input$lv_use_gps, session$sendCustomMessage("lv_ask", list(why = "asked")))

  observeEvent(input$lv_geo, {
    g <- input$lv_geo
    if (isTRUE(g$ok) && lv_ok_spot(g$lat, g$lon)) {
      use_spot("your area", g$lat, g$lon)
      if (identical(g$why, "asked")) {
        keep(list(mode = "gps"))                    # remember the choice, not the spot
        removeModal()
      }
    } else if (identical(g$why, "asked")) {
      showModal(lv_modal("Location is off or blocked for this site. Type your city or ZIP code instead."))
    } else {
      use_default(off = TRUE)                        # saved choice, but the browser said no today
    }
  })

  observeEvent(input$lv_find, {
    q <- input$lv_city %||% ""
    pl <- lv_find_place(q)
    if (is.null(pl)) {
      showModal(lv_modal(sprintf("Couldn't find \u201C%s\u201D. Try the city and state, like Chicago, IL, or a ZIP code.",
                                 substr(trimws(q), 1, 40))))
      return()
    }
    use_spot(pl$name, pl$lat, pl$lon)
    keep(list(mode = "city", name = pl$name, lat = pl$lat, lon = pl$lon))
    removeModal()
  })

  observeEvent(input$lv_skip, {
    use_default()
    keep(list(mode = "default"))
    removeModal()
  })

  # The forecast: fetched when the spot changes, then every 30 minutes
  observe({
    loc <- rv$lv_loc
    if (is.null(loc)) return()
    key <- sprintf("%.2f,%.2f", loc$lat, loc$lon)
    now <- as.numeric(Sys.time())
    fresh <- identical(cache$key, key) && !is.null(cache$at) &&
             now - cache$at < 60 * (if (is.null(cache$res)) LV_RETRY_MIN else LV_REFRESH_MIN)
    if (!fresh) {
      cache$key <- key; cache$at <- now
      cache$res <- lv_fetch(loc$lat, loc$lon)
    }
    wait <- 60 * (if (is.null(cache$res)) LV_RETRY_MIN else LV_REFRESH_MIN) - (now - cache$at)
    invalidateLater(max(5, wait) * 1000)
    res <- cache$res %||% list(kind = "clear", desc = "dry", source = NULL)
    if (!identical(isolate(rv$lv_now), res)) rv$lv_now <- res
  })
}
