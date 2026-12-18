# ============================================================
# Court Legends  -  Game Boy battle look (its own module)
#
# Draws 1v1 and 2v2 battles like an old Game Boy game, from Q's concept art:
#   - 4 shades of Game Boy green and a pixel font
#   - their creature top right with its info box, yours bottom left
#   - stamina bars styled like HP bars, the score across the top
#   - a text box that types out each play
#   - the move menu as a 2-column grid
#
# Only the look changes. Every button keeps the same id as the classic screen
# (mv_Jumper, df_Block, duo_act and so on), so the battle rules in app.R run
# exactly the same either way.
#
# The look is a setting: "Battle look" on the Coach Center hub, or the switch
# under any battle, flips between Game Boy and Classic. It's saved with your
# creature. If this file is missing or breaks, the classic screens are used.
#
# Sprites are 40x40 pixel grids, one letter per pixel, like the world maps:
#   "."  clear      "0"  darkest green   "1"  dark green
#   "2"  light green   "3"  lightest green
# Creatures without their own sprite yet use the plain "Ball" sprite.
#
# At night (8 PM to 6 AM in the living world), the 4 greens switch to darker
# night shades (GB_NIGHT_PAL). living_world.R decides when; gb_night_css()
# below says how. The sprites follow along because each pixel is drawn in
# its shade's color variable.
# ============================================================

GB_LOOKS <- c("gameboy", "classic")
GB_PAL <- c("0" = "#0f380f", "1" = "#306230", "2" = "#8bac0f", "3" = "#9bbc0f")
# Night shades: darker and a little cooler. Text stays easy to read
# (darkest on lightest about 7 to 1, darkest on light about 5 to 1).
GB_NIGHT_PAL <- c("0" = "#030c09", "1" = "#1b3b2d", "2" = "#6a8b44", "3" = "#86a652")

GB_SPRITES <- list(
  Blazehoop = c(
    "........................................",
    "........................................",
    ".............0.....00.....0.............",
    ".............0.....00.....0.............",
    ".............00....00....00.............",
    ".............00...0110...00.............",
    "............0110..0110..0110............",
    "............0110..0330..0110............",
    "............0111001331001110............",
    "............0111113333111110............",
    "...........011111133331111110...........",
    "...........011100000000001110...........",
    "...........010022222022220010...........",
    "...........002222222022222200...........",
    "..........00222222220222222200..........",
    "..........00023222220222222000..........",
    ".........0220333222202222220220.........",
    ".........0223033322202222202220.........",
    "........022230032222022220022210........",
    "........022223032222022220222210........",
    "........022222002222022200222210........",
    ".......02222222022220222022222110.......",
    ".......02222222022220222022222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222022220222022222110.......",
    ".......02222222022220222022221110.......",
    "........02222200222202220022000000......",
    "........02222202222202222022011110......",
    "........02222002222202222002011110......",
    ".........0222022222202222201000000......",
    ".........0220222222202222210110.........",
    "..........00022222220222111000..........",
    "..........00222222220221111100..........",
    "............0012222101111100............",
    "..............001111011100..............",
    "............2222000000002222............",
    "......2222222222222222222222222222......",
    ".....222222222222222222222222222222.....",
    ".......22222222222222222222222222.......",
    "........................................"),
  Swishtail = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    ".........000................000.........",
    "........0110................0110........",
    "........0110................0110........",
    "........01110..............01110........",
    "........01110..0000000000..01110........",
    "........011110022222022220011110........",
    ".........0110222222202222220110.........",
    ".........0002222222202222222000.........",
    "..........00033222220222222000..........",
    ".........0220033222202222200210.........",
    ".........0223033322202222202220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220330002000033022210........",
    ".......02222203300020000330222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222022220222022222110.......",
    "........022222202222022202222110........",
    "........0222220022220222002221100.......",
    "........02222202222202222022111000......",
    "........022220022222022220011110000.....",
    ".........0222022222202222201110..000....",
    "..........02022222220222211010.....00...",
    "..........00022222220222111000.....00...",
    "..........00222222220211111100.....00...",
    "............0011111101111100.......00...",
    "..............001111011100.........00...",
    "................00000000...........00...",
    "...............2222222222.........00....",
    ".......22222222222222222222222222.00....",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Dunkadon = c(
    "........................................",
    "........................................",
    "......0..........................0......",
    "......00........................00......",
    ".......00......................00.......",
    ".......010....................010.......",
    ".......0110..................0110.......",
    "........0110................0110........",
    "........011100............001110........",
    "........011111000000000000111110........",
    "........011110022222022220011110........",
    ".........0100222222202222220010.........",
    ".........0002222222202222222000.........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022230032222022220022210........",
    "........022223000222022000222210........",
    "........022222200022020002222210........",
    ".......02222222220020002222222110.......",
    ".......02222222222220222222222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    "........022222222222022222222110........",
    "........022222222222022222222110........",
    "........022222000000000000221110........",
    "........022222200330033002211110........",
    ".........0222220300330030221110.........",
    "..........02222000000000011110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................"),
  Rimrattler = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "..............000000000..........000000.",
    "............0022220222200........011110.",
    "...........0222222022222200......011110.",
    "..........022222220222222220.....000000.",
    ".........02233222202222222220....000000.",
    "........022333322202222222220....011110.",
    ".......02223333222022222222210...011110.",
    ".......02223333222022222222220...000000.",
    ".......022223000220220022222210..000000.",
    "......0222222000220200002222210..011110.",
    "......0222222000220200002222210..011110.",
    "......0222222222220222222222210..000000.",
    "......0000000000000000000000000....00...",
    "......0222222222220222222222110....00...",
    "......0222222222220222222222110....00...",
    "......0222222222220222222221110....00...",
    ".......022222220220222222221110....00...",
    ".......022222220000000222211100..0000...",
    "........0222222222002222211110000000....",
    "........022222222202222211110..00.......",
    ".........0222222220222211110............",
    "..........02222222022111110.............",
    "...........001111101111110..............",
    ".............001110111000...............",
    "...............0000000..................",
    "..............22222222222...............",
    ".......2222222222222222222222222........",
    ".....22222222222222222222222222222......",
    "......222222222222222222222222222.......",
    "..........222222222222222222............",
    "........................................"),
  Ball = c(
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "........................................",
    "...............0000000000...............",
    ".............00222220222200.............",
    "............0222222202222220............",
    "...........022222222022222220...........",
    "..........02233222220222222220..........",
    ".........0223333222202222222210.........",
    ".........0223333322202222222220.........",
    "........022233000022020000222210........",
    "........022220333302003333022210........",
    "........022220300302003003022210........",
    ".......02222220000220200002222110.......",
    ".......02222220000220200002222110.......",
    ".......00000000000000000000000000.......",
    ".......02222222222220222222222110.......",
    "........022222222222022222222110........",
    "........022222222222022222222110........",
    "........022222222222022222221110........",
    "........022222222222022222211110........",
    ".........0222222222202222221110.........",
    "..........02222222220222211110..........",
    "..........02222222220222111110..........",
    "...........022222222021111110...........",
    "............0011111101111100............",
    "..............001111011100..............",
    "................00000000................",
    "...............2222222222...............",
    ".......22222222222222222222222222.......",
    ".....222222222222222222222222222222.....",
    "......2222222222222222222222222222......",
    "...........222222222222222222...........",
    "........................................")
)

# ---- Sprites -----------------------------------------------------
gb_sprite_key <- function(cr) {
  k <- kind_of(cr)
  k <- if (length(k) == 1 && k %in% names(GB_SPRITES)) k else "Ball"
  # evolved creatures (evolutions.R) get their stage's look: "Blazehoop#1"
  s <- suppressWarnings(as.integer(cr[["evo"]] %||% 0))
  if (length(s) == 1 && !is.na(s) && s > 0) paste0(k, "#", s) else k
}

# One <rect> per run of same-colored pixels, scaled up by px with crisp edges
.gb_svg_cache <- new.env()
gb_sprite_svg <- function(key, px = 3) {
  ck <- paste(key, px)
  if (!is.null(.gb_svg_cache[[ck]])) return(.gb_svg_cache[[ck]])
  base <- sub("#.*$", "", key)
  g <- GB_SPRITES[[base]] %||% GB_SPRITES$Ball
  stage <- suppressWarnings(as.integer(sub("^[^#]*#?", "", key)))
  if (!is.na(stage) && stage > 0 && exists("evo_sprite_grid", mode = "function"))
    g <- tryCatch(evo_sprite_grid(g, stage), error = function(e) g)
  w <- nchar(g[1])
  rects <- character(0)
  for (y in seq_along(g)) {
    r <- rle(strsplit(g[y], "")[[1]])
    x <- 0
    for (i in seq_along(r$lengths)) {
      if (r$values[i] != ".")
        rects <- c(rects, sprintf('<rect class="gp%s" x="%d" y="%d" width="%d" height="1" fill="%s"/>',
                                  r$values[i], x, y - 1, r$lengths[i], GB_PAL[[r$values[i]]]))
      x <- x + r$lengths[i]
    }
  }
  out <- sprintf('<svg class="gb-sprite" aria-hidden="true" width="%d" height="%d" viewBox="0 0 %d %d" shape-rendering="crispEdges">%s</svg>',
                 w * px, length(g) * px, w, length(g), paste(rects, collapse = ""))
  .gb_svg_cache[[ck]] <- out
  out
}
gb_sprite <- function(cr, px = 3) HTML(gb_sprite_svg(gb_sprite_key(cr), px))

# ---- The look setting ------------------------------------------------
# rv$gb_look follows the saved setting on your creature (see gb_server)
gb_look <- function(rv) {
  l <- rv$gb_look %||% "gameboy"
  if (l %in% GB_LOOKS) l else "gameboy"
}
gb_on <- function(rv) identical(gb_look(rv), "gameboy")
gb_look_label <- function(rv) sprintf("Battle look: %s", if (gb_on(rv)) "Game Boy" else "Classic")

# ---- Small pieces ------------------------------------------------
gb_bar <- function(frac) {
  div(class = "gb-bar",
      div(class = "gb-bar-fill", style = sprintf("width:%d%%;", gb_fill_pct(frac))))
}
# Any stamina left shows at least a sliver, so a tired creature's bar never looks empty
gb_fill_pct <- function(frac) {
  f <- max(0, min(1, as.numeric(frac %||% 0)))
  if (is.na(f) || f <= 0) 0L else max(3L, as.integer(round(100 * f)))
}
gb_ball_dot <- function() {
  HTML('<svg class="gb-dot" aria-label="has the ball" role="img" width="9" height="9" viewBox="0 0 10 10"><circle class="gp0" cx="5" cy="5" r="4" fill="#0f380f"/></svg>')
}

# Low stamina: under a quarter of the max. The bar blinks, the label reads
# LOW, and if it has the ball the sprite bobs slower (like low HP in the old games)
GB_LOW_FRAC <- 0.25
gb_is_low <- function(cr) (cr$stamina %||% 0) < GB_LOW_FRAC * max(1, cr$max_stamina %||% 1)

# A sprite's spot: bobs when it has the ball, slower when tired, blinks when
# scored on (hit), and gives a soft blink when stopped: stop is "block"
# (two blinks), "steal" (one blink) or "" (nothing)
gb_spot_class <- function(base, cr, ball = FALSE, hit = FALSE, stop = "") {
  paste(base, if (ball) "gb-hasball", if (gb_is_low(cr)) "gb-tired",
        if (isTRUE(hit)) "gb-hit" else if (stop %in% c("block", "steal")) paste0("gb-", stop))
}

# An info box: name, level, stamina bar (like an HP bar), a short line under it
gb_info <- function(cr, sub = NULL, nums = FALSE, ball = FALSE, side = "them", small = FALSE) {
  sta <- cr$stamina %||% 0; mx <- max(1, cr$max_stamina %||% 1)
  low <- gb_is_low(cr)
  sub <- sub[!is.na(sub) & nzchar(sub)]
  div(class = paste("gb-info", paste0("gb-info-", side), if (small) "gb-info-sm", if (low) "gb-low"),
      div(class = "gb-info-top",
          span(class = "gb-name", toupper(cr$name %||% "???")),
          span(class = "gb-lv", if (ball) gb_ball_dot(), sprintf("Lv%d", cr$level %||% 1))),
      div(class = "gb-sta", span(class = "gb-sta-label", if (low) "LOW" else "STA"), gb_bar(sta / mx)),
      if (nums) div(class = "gb-nums", sprintf("%d/ %d", round(sta), round(mx))),
      if (length(sub)) div(class = "gb-sub", toupper(paste(sub, collapse = " \u00b7 "))))
}

# Creature names in CAPS inside the text box, like the old games
gb_shout <- function(txt, crs) {
  for (cr in crs) {
    n <- cr$name
    if (length(n) == 1 && !is.na(n) && nzchar(n)) txt <- gsub(n, toupper(n), txt, fixed = TRUE)
  }
  txt
}
# type = FALSE: the text is shown whole right away (used once the battle is over)
gb_textbox <- function(lines, type = TRUE) {
  lines <- lines[!is.na(lines) & nzchar(lines)]
  div(class = "gb-text", title = if (type) "Tap to skip",
      lapply(lines, function(l) tags$p(class = if (type) "gb-type", l)),
      span(class = "gb-arrow"))
}
gb_persona <- function(cr) cr$persona %||% ""
gb_score <- function(you, them, target) sprintf("YOU %d \u00b7 %d CPU \u00b7 TO %d", you, them, target)
gb_short <- function(m) if (identical(m, "Three")) "Three" else sub(" Three$", " 3", m)

# Opening lines (oldest first) before anyone has played a possession,
# otherwise just the newest play
gb_story <- function(log, fresh) {
  if (!length(log)) return(character(0))
  if (fresh) rev(head(log, 4)) else head(log, 1)
}

# ---- Buttons -------------------------------------------------------
gb_btn_body <- function(name, sub = NULL) {
  tagList(span(class = "gb-mv-name", toupper(name)),
          if (length(sub) && nzchar(sub)) span(class = "gb-mv-sub", toupper(sub)))
}
# a Shiny button with the same id the classic screen uses
gb_btn <- function(id, name, sub = NULL, cls = NULL, disabled = FALSE) {
  b <- actionButton(id, gb_btn_body(name, sub), class = paste("gb-mv", cls))
  if (disabled) b$attribs$disabled <- "disabled"
  b
}
# a 2v2 button, sent the same way as the classic 2v2 screen sends it
gb_act <- function(code, name, sub = NULL, cls = NULL) {
  tags$button(type = "button", class = paste("btn gb-mv", cls),
              onclick = sprintf("Shiny.setInputValue('duo_act', '%s', {priority:'event'})", code),
              gb_btn_body(name, sub))
}
gb_move_sub <- function(m) {
  if (identical(m, "Rest")) return("+30 STA")
  mv <- moves[[m]] %||% lo_call("lo_move", NULL, m)
  if (is.null(mv)) return(NULL)
  sprintf("%d PTS  -%d STA", mv$pts, mv$cost)
}
gb_def_sub <- function(d) {
  c0 <- def_moves[[d]]$cost %||% 0
  if (c0 < 0) sprintf("+%d STA  NO D", -c0) else sprintf("-%d STA", c0)
}
gb_spec_name <- function(k) {
  tryCatch(DS_SPECIALISTS[[k]]$name %||% "Specialty", error = function(e) "Specialty")
}
gb_spec_sub <- function(k) {
  cost <- tryCatch(DS_SPECIALISTS[[k]]$cost, error = function(e) NULL)
  if (is.null(cost)) "SPECIAL" else sprintf("-%d STA  SPECIAL", cost)
}

# ---- Battle intro ----------------------------------------------------
# The first time a battle is drawn: the creatures slide in from opposite
# sides, the court flashes, and the text box calls out who's playing.
gb_scouting <- function(log) unique(rev(grep("^Scouting report", log, value = TRUE)))
gb_and <- function(crs) paste(vapply(crs, function(x) x$name %||% "???", ""), collapse = " and ")
gb_intro_lines <- function(theirs, yours, opponent, log) {
  open <- if (is.null(opponent)) {
    if (length(theirs) == 1) sprintf("A wild %s wants to hoop!", gb_and(theirs))
    else sprintf("A pickup duo wants to hoop: %s!", gb_and(theirs))
  } else sprintf("%s sends out %s!", opponent, gb_and(theirs))
  c(open, sprintf("Go, %s!", gb_and(yours)), gb_scouting(log),
    if (exists("lw_call", mode = "function")) lw_call("lw_log_lines", character(0), log))   # rain and night (living_world.R)
}

# ---- 1v1 -----------------------------------------------------------
# The menu is drawn once per battle, like the classic screen; output$phase_css
# in app.R hides the offense or defense group, a used signature move and so on.
gb_menu_1v1 <- function(p) {
  s <- sig_moves[[kind_of(p)]]
  carried <- lo_call("lo_off_buttons", setdiff(names(moves), "Rest"), p)
  k <- ds_call("ds_active", NULL, p)
  div(class = "gb-menu gb-menu-1v1",
      div(class = "off-group gb-grid",
          lapply(carried, function(m) gb_btn(paste0("mv_", m), gb_short(m), gb_move_sub(m))),
          if (!is.null(s) && lo_call("lo_carries_sig", TRUE, p)) {
            if ((p$level %||% 1) < SIG_LEVEL) gb_btn("mv_Sig", s$name, sprintf("Unlocks at Lv %d", SIG_LEVEL), "gb-sig", disabled = TRUE)
            else gb_btn("mv_Sig", s$name, sprintf("%d PTS  1X A GAME", s$pts), "gb-sig")
          },
          gb_btn("mv_Rest", "Rest", "+30 STA"),
          gb_btn("mv_Drink", "Gatorade", "+40 STA")),
      div(class = "def-group gb-grid",
          lapply(names(def_moves), function(d) gb_btn(paste0("df_", d), d, gb_def_sub(d))),
          if (!is.null(k)) gb_btn("df_Spec", gb_spec_name(k), gb_spec_sub(k), "gb-sig")))
}

# hit = c(you, them): who just got scored on, so their sprite blinks
# stop = c(you, them): "block", "steal" or "" for who just got stopped
gb_field_1v1 <- function(p, cpu, target, log, phase, winner, opponent, leader, fresh,
                         hit = c(FALSE, FALSE), stop = c("", ""), intro = FALSE) {
  title <- if (isTRUE(leader)) paste("GYM LEADER", toupper(opponent))
           else if (!is.null(opponent)) toupper(opponent) else "WILD BATTLE"
  you_ball  <- is.null(winner) && phase == "offense"
  them_ball <- is.null(winner) && phase != "offense"
  lines <- if (!is.null(winner)) {
    c(head(log, 1),
      if (winner == "player") sprintf("YOU WIN! %d-%d", p$points, cpu$points)
      else sprintf("You lost %d-%d.", p$points, cpu$points))
  } else {
    story <- if (intro) gb_intro_lines(list(cpu), list(p), opponent, log) else gb_story(log, fresh)
    if (phase == "offense") c(story, sprintf("What will %s do?", p$name))
    else c(story, sprintf("%s has the ball! Pick your D.", cpu$name), ds_call("ds_status_line", NULL, p))
  }
  lines <- gb_shout(lines, list(p, cpu))
  you_sub <- c(if (!is.null(k <- ds_call("ds_active", NULL, p))) gb_spec_name(k),
               if ((p$drinks %||% 0) > 0) sprintf("Gatorade x%d", p$drinks))
  tagList(
    div(class = "gb-top", span(title), span(gb_score(p$points, cpu$points, target))),
    div(class = paste("gb-field", if (intro) "gb-intro"),
        div(class = "gb-row gb-row-them",
            gb_info(cpu, sub = gb_persona(cpu), ball = them_ball, side = "them"),
            div(class = gb_spot_class("gb-spot", cpu, them_ball, hit[2], stop[2]), gb_sprite(cpu, 3))),
        div(class = "gb-court"),
        div(class = "gb-row gb-row-you",
            div(class = gb_spot_class("gb-spot", p, you_ball, hit[1], stop[1]), gb_sprite(p, 3)),
            gb_info(p, sub = you_sub, nums = TRUE, ball = you_ball, side = "you")),
        gb_textbox(lines, type = is.null(winner))))
}

# ---- 2v2 -----------------------------------------------------------
gb_pair <- function(front, back, w = 160, h = 138, back_px = 2, front_px = 3, ball = FALSE,
                    hit_front = FALSE, hit_back = FALSE, stop_front = "", stop_back = "") {
  div(class = "gb-pair", style = sprintf("width:%dpx;height:%dpx;", w, h),
      div(class = gb_spot_class("gb-pair-back", back, FALSE, hit_back, stop_back), gb_sprite(back, back_px)),
      div(class = gb_spot_class("gb-pair-front", front, ball, hit_front, stop_front), gb_sprite(front, front_px)))
}

# hit_you / hit_them: which of each team (1, 2) just got scored on
gb_field_2v2 <- function(tm, cp, target, log, phase, winner, opponent, sel, assist, shooter, fresh, tp,
                         hit_you = c(FALSE, FALSE), hit_them = c(FALSE, FALSE),
                         stop_you = c("", ""), stop_them = c("", ""), intro = FALSE) {
  you <- tp(tm); them <- tp(cp)
  title <- sprintf("2V2 \u00b7 %s", toupper(opponent %||% "Pickup game"))
  off <- is.null(winner) && phase == "offense"
  def <- is.null(winner) && phase != "offense"
  crs <- c(tm, cp)
  # who's doing what
  you_role <- function(i) {
    if (off) { if (i == sel) (if (assist) "Open look +8%" else "Has the ball") else "Partner" }
    else if (def) { if (i == shooter) sprintf("Guarding %s", cp[[shooter]]$name) else "Help D" }
    else if (i == 1) "You" else "Partner"
  }
  them_role <- function(i) {
    if (def) { if (i == shooter) "Has the ball" else "Spotting up" }
    else if (off) { if (i == sel) sprintf("Guarding %s", tm[[sel]]$name) else "Help D" }
    else ""
  }
  lines <- if (!is.null(winner)) {
    c(head(log, 1),
      if (winner == "player") sprintf("YOUR TEAM WINS! %d-%d", you, them) else sprintf("Your team lost %d-%d.", you, them))
  } else if (off) {
    c(if (intro) gb_intro_lines(cp, tm, opponent, log) else gb_story(log, fresh),
      if (assist) sprintf("%s is open! What will %s do?", tm[[sel]]$name, tm[[sel]]$name)
      else sprintf("What will %s do?", tm[[sel]]$name))
  } else {
    c(if (intro) gb_intro_lines(cp, tm, opponent, log) else gb_story(log, fresh),
      sprintf("%s has the ball! %s is guarding.", cp[[shooter]]$name, tm[[shooter]]$name),
      ds_call("ds_status_line", NULL, tm[[shooter]]))
  }
  lines <- gb_shout(lines, crs)
  # the one in the play stands in front
  yf <- if (off) sel else if (def) shooter else 1
  tf <- if (def) shooter else if (off) sel else 1
  tagList(
    div(class = "gb-top", span(title), span(gb_score(you, them, target))),
    div(class = paste("gb-field gb-duo", if (intro) "gb-intro"),
        div(class = "gb-row gb-row-them",
            div(class = "gb-stack",
                lapply(1:2, function(i) gb_info(cp[[i]], sub = c(gb_persona(cp[[i]]), them_role(i)),
                                                 ball = def && i == shooter, side = "them", small = TRUE))),
            gb_pair(cp[[tf]], cp[[3 - tf]], w = 150, h = 108, back_px = 2, front_px = 2, ball = def,
                    hit_front = hit_them[tf], hit_back = hit_them[3 - tf],
                    stop_front = stop_them[tf], stop_back = stop_them[3 - tf])),
        div(class = "gb-court"),
        div(class = "gb-row gb-row-you",
            gb_pair(tm[[yf]], tm[[3 - yf]], ball = off,
                    hit_front = hit_you[yf], hit_back = hit_you[3 - yf],
                    stop_front = stop_you[yf], stop_back = stop_you[3 - yf]),
            div(class = "gb-stack",
                lapply(1:2, function(i) gb_info(tm[[i]], sub = you_role(i), nums = TRUE,
                                                 ball = off && i == sel, side = "you", small = TRUE)))),
        gb_textbox(lines, type = is.null(winner))))
}

# Same choices as the classic 2v2 screen (duo_controls in app.R), shorter labels
gb_menu_2v2 <- function(rv, tp) {
  tm <- rv$team
  if (!is.null(rv$winner)) {
    return(div(class = "gb-result",
      div(class = paste("result", if (rv$winner == "player") "win" else "lose"),
          if (rv$winner == "player") sprintf("YOUR TEAM WINS! %d-%d", tp(tm), tp(rv$cpus))
          else sprintf("Your team lost %d-%d", tp(tm), tp(rv$cpus))),
      div(class = "summary", lapply(rv$summary, function(l)
        div(class = if (grepl("LEVEL UP", l)) "lvl" else NULL, l))),
      if (isTRUE(get0("EV_ON", ifnotfound = FALSE))) uiOutput("evo_offer"),
      actionButton("to_town_after", "Back to the map")))
  }
  if (rv$phase == "offense") {
    i <- rv$duo_sel; sh <- tm[[i]]; other <- tm[[3 - i]]
    s <- sig_moves[[kind_of(sh)]]
    div(class = "gb-menu", div(class = "gb-grid",
      lapply(lo_call("lo_off_buttons", setdiff(names(moves), "Rest"), sh), function(m)
        gb_act(paste0("mv:", m), gb_short(m), gb_move_sub(m))),
      if (!is.null(s) && sig_ready(sh) && lo_call("lo_carries_sig", TRUE, sh))
        gb_act("mv:Sig", s$name, sprintf("%d PTS  -%d STA", s$pts, s$cost), "gb-sig"),
      if (!rv$duo_assist) gb_act("pass", "Pass", sprintf("To %s +8%%", other$name)),
      if (isTRUE(get0("CL_DUO_ON", ifnotfound = FALSE))) lapply(cl_duo_play_codes(tm, rv$duo_sel, rv$duo_assist, cl_duo_allowed), function(name) gb_act(paste0("combo:", name), name, sprintf("-%d PASS STA", cl_duo_plays[[name]]$cost))),
      if (i == 2) gb_act("auto", "Partner call", sprintf("%s picks", sh$name)),
      gb_act("mv:Rest", "Rest", "+30 STA"),
      if ((tm[[1]]$drinks %||% 0) > 0) gb_act("drink", "Gatorade", sprintf("+40 STA  x%d", tm[[1]]$drinks))))
  } else {
    j <- rv$duo_cpu_shooter; guard <- tm[[j]]; helper <- tm[[3 - j]]
    k <- ds_call("ds_ready", NULL, guard)
    div(class = "gb-menu", div(class = "gb-grid",
      lapply(names(def_moves), function(d) gb_act(paste0("df:", d), d, gb_def_sub(d))),
      if (!is.null(k)) {
        a <- ds_call("ds_active", NULL, guard)
        gb_act("df:Spec", gb_spec_name(a), gb_spec_sub(a), "gb-sig")
      },
      gb_act("df:Double", "Double team", sprintf("With %s -10 STA", helper$name)),
      if (j == 2) gb_act("df:auto", "Partner call", sprintf("%s picks", guard$name))))
  }
}

# ---- Whole screens (put in output$screen by app.R) -------------------
gb_footer <- function() {
  div(class = "gb-foot",
      tags$details(class = "gb-log", ontoggle = "$(this).trigger('shown')",
                   tags$summary(span(class = "gb-log-mark"), "PLAY-BY-PLAY"),
                   div(class = "log", uiOutput("log"))),
      actionButton("gb_look", "Switch to the classic look", class = "gb-switch"))
}
gb_screen_1v1 <- function(p) {
  div(class = "gb-screen", gb_assets(),
      uiOutput("gb_field"),
      uiOutput("phase_css"),
      uiOutput("gb_menu_css"),
      gb_menu_1v1(p),
      div(class = "gb-result", uiOutput("result")),
      gb_footer())
}
gb_screen_2v2 <- function() {
  div(class = "gb-screen", gb_assets(),
      uiOutput("gb_duo_field"),
      uiOutput("gb_duo_menu"),
      gb_footer())
}

# ---- Server side -----------------------------------------------------
# team_pts and duo_target come from the 2v2 code in app.R's server
gb_server <- function(input, output, rv, team_pts, duo_target) {
  # Once the battle is over both button groups are hidden, so hide their box too
  # (it showed as an empty bar under the field)
  output$gb_menu_css <- renderUI({
    if (identical(rv$stage, "battle") && !is.null(rv$winner)) tags$style(HTML(".gb-menu-1v1 { display: none; }"))
  })
  # The play-by-play sits in a folded box. Keep it drawn while folded, so it's
  # there the moment it's opened (Shiny doesn't notice a box opening)
  try(outputOptions(output, "log", suspendWhenHidden = FALSE), silent = TRUE)

  # keep the look in step with the creature's saved setting (save slots too)
  observe({
    l <- rv$player$battle_look %||% "gameboy"
    if (!identical(isolate(rv$gb_look), l)) rv$gb_look <- l
  })

  observeEvent(input$gb_look, {
    new <- if (gb_on(rv)) "classic" else "gameboy"
    p <- rv$player
    if (!is.null(p)) {
      p$battle_look <- new
      rv$player <- p
      # mid-battle it's saved with the result; otherwise right away
      if (!(rv$stage %in% c("battle", "duo"))) save_game(p)
    }
    if (identical(rv$stage, "duo") && length(rv$team)) {
      tm <- rv$team; tm[[1]]$battle_look <- new; rv$team <- tm   # the 2v2 result is saved from here
    }
    rv$gb_look <- new
  })

  fresh <- function() !length(rv$read_off) && !length(rv$read_def)

  # Who just got scored on? Compare each creature's points with the last
  # time the field was drawn. Kept outside rv so it doesn't redraw anything.
  last <- new.env()
  scored <- function(key, pts) {
    old <- last[[key]]
    last[[key]] <- pts
    if (is.null(old) || length(old) != length(pts)) return(rep(FALSE, length(pts)))
    pts > old
  }
  # Play the intro on the first draw of each battle only (not again after a
  # pass or a look switch). It's armed again once a possession has been played.
  intro <- function(key) {
    if (!fresh()) { last[[key]] <- FALSE; return(FALSE) }
    if (isTRUE(last[[key]])) return(FALSE)
    last[[key]] <- TRUE
    TRUE
  }

  # Was the shot that just happened blocked ("block"), or the ball stolen
  # ("steal")? Looks only at the log lines added since the last draw.
  stopped <- function(key, log) {
    n <- length(log); old <- last[[key]] %||% n
    last[[key]] <- n
    if (n <= old) return("")
    new <- head(log, n - old)
    if (any(grepl("STOLEN!", new, fixed = TRUE))) "steal"
    else if (any(grepl("BLOCKED!", new, fixed = TRUE))) "block" else ""
  }

  output$gb_field <- renderUI({
    req(rv$stage == "battle", rv$player, rv$cpu)
    leader <- !is.null(rv$opponent_id) && isTRUE(TRAINERS[[rv$opponent_id]]$leader)
    up <- scored("1v1", c(rv$player$points %||% 0, rv$cpu$points %||% 0))
    # who had the ball last time we drew it: they're the one who got stopped
    was_off <- identical(last$phase1, "offense"); last$phase1 <- rv$phase
    st <- stopped("1v1 log", rv$log)
    # you scored -> they blink; they scored -> you blink
    gb_field_1v1(rv$player, rv$cpu, rv$target, rv$log, rv$phase, rv$winner,
                 rv$opponent, leader, fresh(), hit = rev(up), stop = ifelse(c(was_off, !was_off), st, ""),
                 intro = intro("1v1 intro"))
  })

  output$gb_duo_field <- renderUI({
    req(rv$stage == "duo", length(rv$team) == 2, length(rv$cpus) == 2)
    # matchups are by slot: your 1 guards their 1, your 2 guards their 2
    up_you  <- scored("2v2 you",  sapply(rv$team, function(x) x$points %||% 0))
    up_them <- scored("2v2 them", sapply(rv$cpus, function(x) x$points %||% 0))
    # the shooter from last time we drew it: your ball handler, or theirs
    was_off <- identical(last$phase2, "offense")
    who <- if (was_off) last$sel2 %||% 1 else last$shooter2 %||% 1
    last$phase2 <- rv$phase; last$sel2 <- rv$duo_sel; last$shooter2 <- rv$duo_cpu_shooter %||% 1
    st <- stopped("2v2 log", rv$log)
    shooter <- seq_len(2) == who
    stop_you  <- ifelse(was_off & shooter, st, "")
    stop_them <- ifelse(!was_off & shooter, st, "")
    gb_field_2v2(rv$team, rv$cpus, duo_target, rv$log, rv$phase, rv$winner, rv$opponent,
                 rv$duo_sel, isTRUE(rv$duo_assist), rv$duo_cpu_shooter %||% 1, fresh(), team_pts,
                 hit_you = up_them, hit_them = up_you,
                 stop_you = stop_you, stop_them = stop_them, intro = intro("2v2 intro"))
  })

  output$gb_duo_menu <- renderUI({
    req(rv$stage == "duo", length(rv$team) == 2)
    gb_menu_2v2(rv, team_pts)
  })
}

# ---- Font, colors and the typing text box ----------------------------
gb_css <- "
.gb-screen { --gb0: #0f380f; --gb1: #306230; --gb2: #8bac0f; --gb3: #9bbc0f;
  max-width: 420px; margin: 0 auto 18px; background: var(--gb0); padding: 12px; border-radius: 10px;
  font-family: 'Press Start 2P', 'Courier New', monospace; color: var(--gb0); }
.gb-screen * { box-sizing: border-box; }
.gb-top { display: flex; justify-content: space-between; gap: 10px; color: var(--gb3);
  font-size: 9px; line-height: 14px; letter-spacing: 1px; margin: 2px 2px 10px; }
.gb-top span:first-child { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.gb-top span:last-child { white-space: nowrap; }
.gb-field { background: var(--gb3); border: 4px solid var(--gb1); border-radius: 6px; padding: 10px;
  display: flex; flex-direction: column; gap: 6px; }
.gb-row { display: flex; justify-content: space-between; align-items: flex-end; gap: 8px; }
.gb-row-them { align-items: flex-start; }
.gb-info { flex: 1 1 auto; min-width: 0; max-width: 210px; background: var(--gb3);
  border: 3px solid var(--gb0); padding: 8px 10px; }
.gb-info-them { border-radius: 4px 4px 4px 14px; }
.gb-info-you { border-radius: 4px 4px 14px 4px; }
.gb-info-top { display: flex; justify-content: space-between; gap: 6px; font-size: 10px; line-height: 14px; }
.gb-name { min-width: 0; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.gb-lv { display: flex; align-items: center; gap: 4px; white-space: nowrap; }
.gb-sta { display: flex; align-items: center; gap: 6px; margin-top: 8px; font-size: 7px; }
.gb-bar { position: relative; flex: 1 1 auto; height: 8px; border: 2px solid var(--gb0);
  border-radius: 3px; background: var(--gb2); overflow: hidden; }
.gb-bar-fill { position: absolute; left: 0; top: 0; bottom: 0; background: var(--gb0); transition: width 0.4s steps(6); }
.gb-nums { text-align: right; font-size: 8px; margin-top: 6px; }
.gb-sub { font-size: 7px; line-height: 11px; margin-top: 6px; }
.gb-spot { flex: 0 0 auto; line-height: 0; }
.gb-sprite { display: block; }
.gb-sprite .gp0, .gb-dot .gp0 { fill: var(--gb0, #0f380f); }
.gb-sprite .gp1 { fill: var(--gb1, #306230); }
.gb-sprite .gp2 { fill: var(--gb2, #8bac0f); }
.gb-sprite .gp3 { fill: var(--gb3, #9bbc0f); }
.gb-court { height: 4px; background: var(--gb2); margin: 2px -10px; }
.gb-text { position: relative; background: var(--gb3); border: 4px double var(--gb0); border-radius: 6px;
  padding: 12px 14px 22px; margin-top: 4px; min-height: 84px; cursor: pointer; }
.gb-text p { margin: 0 0 6px; font-size: 10px; line-height: 18px; overflow-wrap: break-word; }
.gb-arrow { position: absolute; right: 12px; bottom: 9px; width: 0; height: 0;
  border-left: 5px solid transparent; border-right: 5px solid transparent; border-top: 7px solid var(--gb0);
  animation: gb-blink 1s steps(1) infinite; }
@keyframes gb-blink { 50% { opacity: 0; } }
.gb-hasball .gb-sprite { animation: gb-bob 0.8s steps(1) infinite; }
@keyframes gb-bob { 50% { transform: translateY(-3px); } }
.gb-low .gb-sta-label { animation: gb-dim 0.6s steps(1) infinite; }
.gb-low .gb-sta-label { font-weight: bold; }
.gb-hasball.gb-tired .gb-sprite { animation-duration: 1.6s; }
.gb-hit { animation: gb-blink 0.2s steps(1) 4; }
/* battle intro: slide in from opposite sides in 8 steps, then the court flashes once */
.gb-intro .gb-row-them .gb-spot, .gb-intro .gb-row-them .gb-pair { animation: gb-in-right 0.7s steps(8) both; }
.gb-intro .gb-row-you .gb-spot, .gb-intro .gb-row-you .gb-pair { animation: gb-in-left 0.7s steps(8) both; }
.gb-intro { animation: gb-court-flash 0.3s steps(1) 0.7s 1; }
@keyframes gb-in-right { from { transform: translateX(240px); } to { transform: none; } }
@keyframes gb-in-left { from { transform: translateX(-240px); } to { transform: none; } }
@keyframes gb-court-flash { 50% { background: var(--gb2); } }
.gb-field { overflow: hidden; }
.gb-block { animation: gb-dim 0.25s steps(1) 2; }
.gb-steal { animation: gb-dim 0.3s steps(1) 1; }
@keyframes gb-dim { 50% { opacity: 0.35; } }
.gb-menu { background: var(--gb3); border: 4px solid var(--gb1); border-radius: 6px; padding: 10px; margin-top: 10px; }
.gb-grid { display: grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 8px; }
.gb-screen .gb-mv { display: flex; flex-direction: column; align-items: flex-start; gap: 6px; width: 100%;
  min-height: 52px; margin: 0; padding: 11px 8px; font-family: inherit; font-size: 9px; font-weight: normal;
  line-height: 13px; text-align: left; white-space: normal; background: var(--gb3); color: var(--gb0);
  border: 3px solid var(--gb0); border-radius: 4px; box-shadow: none; }
.gb-screen .gb-mv:hover, .gb-screen .gb-mv:focus, .gb-screen .gb-mv:active {
  background: var(--gb2); color: var(--gb0); border-color: var(--gb0); outline: none; box-shadow: none; }
.gb-screen .gb-mv:focus-visible { outline: 3px solid var(--gb1); outline-offset: 1px; }
.gb-mv-name { display: flex; align-items: center; gap: 4px; overflow-wrap: anywhere; }
.gb-screen .gb-mv:hover .gb-mv-name::before, .gb-screen .gb-mv:focus .gb-mv-name::before {
  content: ''; flex: 0 0 auto; width: 0; height: 0; border-top: 4px solid transparent;
  border-bottom: 4px solid transparent; border-left: 6px solid var(--gb0); }
.gb-mv-sub { font-size: 7px; line-height: 10px; }
.gb-screen .gb-mv.gb-sig { background: var(--gb2); }
.gb-screen .gb-mv[disabled] { opacity: 0.5; }
.gb-result .result { font-size: 13px; line-height: 20px; font-weight: normal; color: var(--gb3); margin: 14px 2px 8px; }
.gb-result .summary div, .gb-result .stats { color: var(--gb3); font-size: 8px; line-height: 14px; margin: 5px 2px; }
.gb-result .summary .lvl, .gb-result .summary .badge-line { color: var(--gb3); font-size: 9px; font-weight: normal; }
.gb-result .summary .lose { color: var(--gb2); }
.gb-screen .gb-result .btn { display: block; width: 100%; margin: 10px 0 0; padding: 12px 10px; font-family: inherit;
  font-size: 9px; line-height: 14px; font-weight: normal; white-space: normal; text-align: left;
  background: var(--gb3); color: var(--gb0); border: 3px solid var(--gb2); border-radius: 4px; }
.gb-screen .gb-result .btn:hover { background: var(--gb2); color: var(--gb0); }
.gb-foot { display: flex; flex-direction: column; gap: 8px; margin-top: 12px; }
.gb-log summary { color: var(--gb3); font-size: 8px; padding: 6px 2px; cursor: pointer;
  list-style: none; display: flex; align-items: center; gap: 6px; }
.gb-log summary::-webkit-details-marker { display: none; }
.gb-log-mark { width: 0; height: 0; border-top: 4px solid transparent; border-bottom: 4px solid transparent;
  border-left: 6px solid var(--gb3); }
.gb-log[open] .gb-log-mark { border-left: 4px solid transparent; border-right: 4px solid transparent;
  border-top: 6px solid var(--gb3); border-bottom: 0; }
.gb-log .log { margin-top: 6px; max-height: 220px; background: var(--gb3); color: var(--gb0); border-radius: 4px;
  font-family: inherit; font-size: 8px; line-height: 14px; }
.gb-log .log div { margin-bottom: 6px; }
.gb-log .log div:first-child { color: var(--gb0); font-weight: normal; }
.gb-screen .gb-switch { width: 100%; margin: 0; padding: 10px; font-family: inherit; font-size: 8px; line-height: 13px;
  font-weight: normal; white-space: normal; background: transparent; color: var(--gb2);
  border: 2px solid var(--gb1); border-radius: 4px; }
.gb-screen .gb-switch:hover, .gb-screen .gb-switch:focus { background: var(--gb1); color: var(--gb3); }
.gb-stack { flex: 1 1 auto; min-width: 0; max-width: 200px; display: flex; flex-direction: column; gap: 6px; }
.gb-stack .gb-info { max-width: none; }
.gb-info-sm { padding: 6px 8px; }
.gb-info-sm .gb-info-top { font-size: 8px; line-height: 12px; }
.gb-info-sm .gb-sta { margin-top: 6px; font-size: 6px; }
.gb-info-sm .gb-bar { height: 7px; }
.gb-info-sm .gb-nums { font-size: 7px; margin-top: 4px; }
.gb-info-sm .gb-sub { font-size: 6px; line-height: 9px; margin-top: 4px; }
.gb-pair { position: relative; flex: 0 0 auto; }
.gb-pair > div { position: absolute; line-height: 0; }
.gb-pair-back { right: 0; top: 0; }
.gb-pair-front { left: 0; bottom: 0; }
.gb-row-them .gb-pair-back { left: 0; right: auto; top: 0; }
.gb-row-them .gb-pair-front { left: auto; right: 0; top: 20px; bottom: auto; }
@media (max-width: 370px) {
  .gb-screen { padding: 8px; }
  .gb-info-top { font-size: 8px; }
  .gb-text p { font-size: 9px; line-height: 16px; }
}
@media (prefers-reduced-motion: reduce) {
  .gb-screen *, .gb-screen *::before { animation: none !important; transition: none !important; }
}
"

# Types each new line of the text box out, letter by letter. Tap the box to
# skip. With Reduce Motion on, the text just appears.
gb_js <- "
(function () {
  if (window.gbTypeInit) return;
  window.gbTypeInit = true;
  var mq = window.matchMedia ? window.matchMedia('(prefers-reduced-motion: reduce)') : null;
  function typeBox(box) {
    var ps = Array.prototype.slice.call(box.querySelectorAll('.gb-type:not([data-typed])'));
    if (!ps.length) return;
    var texts = ps.map(function (p) { p.setAttribute('data-typed', '1'); return p.textContent; });
    if (mq && mq.matches) return;
    ps.forEach(function (p) { p.textContent = ''; });
    var i = 0, j = 0, timer = null;
    function finish() {
      if (timer) clearInterval(timer);
      timer = null;
      ps.forEach(function (p, k) { p.textContent = texts[k]; });
    }
    box.addEventListener('click', finish);
    // Letters go by the clock, not by how often the timer fires: a phone in
    // Low Power Mode or mid-scroll can slow timers down, and the box used to
    // stop partway. It always ends within about 2 seconds.
    var total = texts.reduce(function (n, t) { return n + t.length; }, 0);
    var per = Math.min(16, 2000 / Math.max(1, total));
    var start = Date.now();
    timer = setInterval(function () {
      if (!document.body.contains(box)) { finish(); return; }
      var n = Math.floor((Date.now() - start) / per);
      if (n >= total) { finish(); return; }
      for (var k = 0; k < ps.length; k++) {
        var t = texts[k];
        ps[k].textContent = t.slice(0, Math.max(0, Math.min(t.length, n)));
        n -= t.length;
      }
    }, 16);
    setTimeout(finish, 2600);
  }
  // Scrolling or leaving the page shows the whole text
  function finishAll() { document.querySelectorAll('.gb-text').forEach(function (b) { b.click && b.dispatchEvent(new Event('click')); }); }
  window.addEventListener('scroll', finishAll, { passive: true });
  document.addEventListener('visibilitychange', finishAll);
  function scan() { document.querySelectorAll('.gb-text').forEach(typeBox); }
  new MutationObserver(scan).observe(document.body, { childList: true, subtree: true });
  scan();
})();
"

# ---- Night ---------------------------------------------------------------
# living_world.R puts this on the page while a Game Boy battle is on at night.
# "html body" makes it win over the day colors in gb_css. With rain, light
# streaks fall on the field behind the creatures and info boxes; with Reduce
# Motion on, they stay still.
gb_night_css <- function(rain = FALSE) {
  pal <- GB_NIGHT_PAL
  out <- sprintf("html body .gb-screen { --gb0: %s; --gb1: %s; --gb2: %s; --gb3: %s; }\n",
                 pal[["0"]], pal[["1"]], pal[["2"]], pal[["3"]])
  if (isTRUE(rain) && exists("lw_rain_css", mode = "function"))
    out <- paste0(out, lw_rain_css("html body .gb-screen .gb-field", "#d6f0b0", 0.45))
  out
}

gb_assets <- function() {
  tagList(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Press+Start+2P&display=swap"),
    tags$style(HTML(gb_css)),
    tags$script(HTML(gb_js)))
}
