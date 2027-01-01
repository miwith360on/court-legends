# ============================================================
# Court Legends  -  Swappable loadouts (its own module)
#
# Each creature knows up to 6 offense moves and carries 4 of them into a game.
# You pick the 4 on the Loadout screen between battles (Coach Center hub).
#
#   Starting moves:  Jumper, Three, Drive
#   Signature move:  joins at level 3, like before (still once a game)
#   New moves:       Floater, Hook Shot, Fadeaway, Step-Back Three, Pump Fake
#
# New moves are learned two ways:
#   Leveling up:  levels 4, 6, 8, 10 and 12 each give one move lesson
#   Coach lab:    from level 3, spend one banked drill on a move lesson
# Knowing 6 already? Learning a new one means forgetting one (never the
# signature move).
#
# Rest and Gatorade are always there and don't take a slot. Defense keeps its
# own buttons; the defense specialty (defense_specialists.R) is its own slot,
# one at a time, so it doesn't use one of the 4.
#
# Each new move plays like one of the starting moves (`like`), so blocks,
# steals, contests, the AI's reads and the defense specialties treat it the same
# way, with a small edge or weakness (`vs`) against one defense.
#
# The AI follows the same limits: computer teams know Jumper, Three, Drive and
# their signature move, which is exactly 4, and never learn new ones.
#
# app.R calls this file only through lo_call(), so if it's missing or broken,
# games run as before with Jumper, Three, Drive and the signature move.
# ============================================================

LO_BASICS  <- c("Jumper", "Three", "Drive")
LO_KNOW    <- 6
LO_CARRY   <- 4
LO_LEVELS  <- c(4, 6, 8, 10, 12)

LO_MOVES <- list(
  Floater = list(like = "Drive", stat = "speed", base = 0.50, pts = 2, cost = 12,
                 vs = list(Block = 0.12),
                 desc = "Soft shot over a big man. Shot blockers have a harder time with it."),
  `Hook Shot` = list(like = "Jumper", stat = "defense", base = 0.36, pts = 2, cost = 12,   # base 0.50 -> 0.36 (balance simulator, Jan 1 2027)
                 vs = list(Block = 0.08),
                 desc = "Post move that runs on your defense stat. Good for bigs."),
  Fadeaway = list(like = "Jumper", stat = "shooting", base = 0.46, pts = 2, cost = 14,
                 vs = list(Contest = 0.07, Block = 0.08),
                 desc = "Leans away from the defender. A hand in the face matters less."),
  `Step-Back Three` = list(like = "Three", stat = "shooting", base = 0.33, pts = 3, cost = 18,
                 vs = list(Contest = 0.06),
                 desc = "Creates space for a three. Shakes off a contest, but costs more stamina."),
  `Pump Fake` = list(like = "Drive", stat = "speed", base = 0.50, pts = 2, cost = 14,
                 vs = list(Block = 0.25, Contest = -0.04),
                 desc = "Gets a shot blocker in the air, then goes up. Weak against a plain contest.")
)
lo_new_names <- function() names(LO_MOVES)

lo_move <- function(m) LO_MOVES[[as.character(m %||% "")]]
lo_like <- function(m) LO_MOVES[[as.character(m %||% "")]]$like %||% m
lo_train <- function(m) {
  mv <- lo_move(m); if (is.null(mv)) return(NULL)
  list(stat = mv$stat, try = if (mv$pts == 3) 3 else 2, make = 1)
}

lo_name <- function(cr, m) {
  if (identical(m, "Sig")) sig_moves[[kind_of(cr)]]$name %||% "Signature move" else m
}
lo_label <- function(m) {
  mv <- lo_move(m); if (is.null(mv)) return(m)
  sprintf("%s (%d pts, -%d stamina)", m, mv$pts, mv$cost)
}
lo_desc <- function(cr, m) {
  if (identical(m, "Sig")) {
    s <- sig_moves[[kind_of(cr)]]
    return(sprintf("Signature move. %s. Once a game.", s$desc %||% ""))
  }
  mv <- lo_move(m)
  if (!is.null(mv)) return(sprintf("%s %d pts, -%d stamina.", mv$desc, mv$pts, mv$cost))
  b <- moves[[m]]
  switch(m,
    Jumper = sprintf("Mid-range shot. %d pts, -%d stamina.", b$pts, b$cost),
    Three  = sprintf("Shot from deep. %d pts, -%d stamina.", b$pts, b$cost),
    Drive  = sprintf("Attack the rim. Blocks hurt it most. %d pts, -%d stamina.", b$pts, b$cost),
    m)
}

# ---- What a creature knows and carries -------------------------
lo_valid <- function(m) m %in% c(LO_BASICS, "Sig", names(LO_MOVES))

lo_known <- function(cr) {
  k <- cr$lo_known %||% LO_BASICS
  k <- unique(k[vapply(k, lo_valid, TRUE)])
  if ((cr$level %||% 1) >= SIG_LEVEL && !("Sig" %in% k)) k <- c(k, "Sig")
  k
}

# Always carries min(4, known): what you picked, topped up from what you know
lo_carry <- function(cr) {
  k <- lo_known(cr)
  cy <- intersect(cr$lo_carry %||% character(0), k)
  want <- min(LO_CARRY, length(k))
  if (length(cy) < want) cy <- c(cy, head(setdiff(k, cy), want - length(cy)))
  head(cy, LO_CARRY)
}

lo_can_use <- function(cr, m) identical(m, "Rest") || m %in% lo_carry(cr)
lo_carries_sig <- function(cr) "Sig" %in% lo_carry(cr)

# Offense buttons to show, in a steady order
lo_off_buttons <- function(cr) {
  cy <- lo_carry(cr)
  c(intersect(LO_BASICS, cy), intersect(names(LO_MOVES), cy))
}

# A pick the creature isn't carrying becomes a carried move that plays the same way
lo_fit <- function(cr, pick) {
  if (lo_can_use(cr, pick)) return(pick)
  cy <- setdiff(lo_carry(cr), "Sig")
  same <- cy[vapply(cy, function(m) identical(lo_like(m), lo_like(pick)), TRUE)]
  out <- if (length(same)) same[[1]] else if (length(cy)) cy[[1]] else "Jumper"
  attributes(out) <- attributes(pick)
  out
}

lo_set_carry <- function(cr, picks) {
  k <- lo_known(cr)
  picks <- unique(as.character(picks %||% character(0)))
  want <- min(LO_CARRY, length(k))
  if (!all(picks %in% k)) return(list(cr = cr, msg = "That move isn't one it knows."))
  if (length(picks) != want) return(list(cr = cr, msg = sprintf("Pick %d moves to carry.", want)))
  cr$lo_carry <- picks
  list(cr = cr, msg = sprintf("%s will carry %s.", cr$name,
                              paste(vapply(picks, function(m) lo_name(cr, m), ""), collapse = ", ")))
}

# ---- Learning ----------------------------------------------------
lo_lessons <- function(cr) {
  max(0, sum(LO_LEVELS <= (cr$level %||% 1)) + (cr$lo_bought %||% 0) - (cr$lo_used %||% 0))
}
lo_learnable <- function(cr) setdiff(names(LO_MOVES), lo_known(cr))
lo_next_level <- function(cr) {
  nx <- LO_LEVELS[LO_LEVELS > (cr$level %||% 1)]
  if (length(nx)) nx[[1]] else NA
}

lo_learn <- function(cr, m, forget = NULL) {
  if (lo_lessons(cr) < 1) return(list(cr = cr, msg = "No move lesson ready."))
  if (!(m %in% lo_learnable(cr))) return(list(cr = cr, msg = "That move can't be learned right now."))
  k <- lo_known(cr)
  cy <- lo_carry(cr)
  if (length(k) >= LO_KNOW) {
    if (is.null(forget) || !nzchar(forget) || !(forget %in% k))
      return(list(cr = cr, msg = sprintf("%s knows %d moves. Pick one to forget first.", cr$name, LO_KNOW)))
    if (identical(forget, "Sig")) return(list(cr = cr, msg = "The signature move can't be forgotten."))
    k <- setdiff(k, forget)
    if (forget %in% cy) cy[cy == forget] <- m
  } else forget <- NULL
  k <- c(k, m)
  cr$lo_known <- k
  cr$lo_used <- (cr$lo_used %||% 0) + 1
  if (length(cy) < LO_CARRY && !(m %in% cy)) cy <- c(cy, m)
  cr$lo_carry <- cy
  msg <- sprintf("%s learned %s%s.", cr$name, m,
                 if (!is.null(forget)) sprintf(" and forgot %s", lo_name(cr, forget)) else "")
  if (m %in% lo_carry(cr)) msg <- paste0(msg, " It's in the loadout.")
  else msg <- paste0(msg, " Swap it into the loadout whenever you want.")
  list(cr = cr, msg = msg)
}

# Coach lab: one banked drill buys one move lesson (from level 3)
lo_drills_ready <- function(p) {
  if (!exists("cd_ready", mode = "function")) return(0)
  tryCatch(cd_ready(p), error = function(e) 0)
}
lo_buy_lesson <- function(p, cr) {
  if ((cr$level %||% 1) < SIG_LEVEL)
    return(list(p = p, cr = cr, ok = FALSE, msg = sprintf("Professor Hoops teaches new moves from level %d.", SIG_LEVEL)))
  if (!length(lo_learnable(cr)))
    return(list(p = p, cr = cr, ok = FALSE, msg = sprintf("%s already knows every move.", cr$name)))
  ready <- lo_drills_ready(p)
  if (ready < 1) return(list(p = p, cr = cr, ok = FALSE, msg = "No drills ready. Finish a game to earn one."))
  p$cd_seen <- cd_games(p) - (ready - 1)
  cr$lo_bought <- (cr$lo_bought %||% 0) + 1
  list(p = p, cr = cr, ok = TRUE,
       msg = sprintf("Professor Hoops: One drill for one new move. Pick what %s learns.", cr$name))
}

# ---- Lines for other screens --------------------------------------
lo_hub_line <- function(p) {
  if (is.null(p)) return(NULL)
  s <- sprintf("Loadout: %s", paste(vapply(lo_carry(p), function(m) lo_name(p, m), ""), collapse = ", "))
  if (lo_lessons(p) > 0 && length(lo_learnable(p))) s <- paste0(s, "  |  A new move is ready to learn")
  s
}
# After a game: say so when a level-up brought a move lesson
lo_level_line <- function(before, after) {
  if (is.null(before) || is.null(after)) return(character(0))
  got <- sum(LO_LEVELS <= (after$level %||% 1)) - sum(LO_LEVELS <= (before$level %||% 1))
  if (got < 1 || !length(lo_learnable(after))) return(character(0))
  sprintf("%s can learn a new move. Open Loadout to pick it.", after$name)
}

# Computer teams: Jumper, Three, Drive and the signature move. Never more than 4.
lo_cpu <- function(cpu) {
  cpu$lo_known <- LO_BASICS
  cpu$lo_carry <- c(LO_BASICS, "Sig")
  cpu
}

# ---- Screen ----------------------------------------------------------
lo_css <- "
.lo .lo-row { display:flex; justify-content:space-between; align-items:center; gap:10px;
  padding:8px 0; border-bottom:1px solid rgba(255,255,255,0.08); }
.lo .lo-name { font-weight:700; }
.lo .lo-tip { font-size:13px; opacity:0.8; }
.lo .lo-msg { margin-top:8px; font-weight:600; }
.lo .checkbox label { font-weight:600; }
"

lo_ui <- function(id) {
  ns <- NS(id)
  div(class = "lo", tags$style(HTML(lo_css)),
      div(class = "card",
          div(class = "who", "Coach Center  |  Loadout"),
          h3("Loadout"),
          div(class = "lo-tip", sprintf(
            "Each creature knows up to %d moves and carries %d into a game. Rest and Gatorade don't take a slot.",
            LO_KNOW, LO_CARRY)),
          uiOutput(ns("panel")),
          uiOutput(ns("msg"))),
      actionButton(ns("back"), "Back", class = "btn-quiet"))
}

lo_server <- function(id, player, set_player, back) {
  moduleServer(id, function(input, output, session) {
    msg <- reactiveVal("")
    squad <- function(p) c(list(p), p$bench %||% list())
    get_cr <- function(p, i) if (i == 0) p else p$bench[[i]]
    put_cr <- function(p, i, cr) {
      if (i == 0) { for (f in COACH_FIELDS) cr[[f]] <- p[[f]]; return(cr) }
      p$bench[[i]] <- cr; p
    }
    slot <- reactive({
      p <- player(); i <- suppressWarnings(as.integer(input$who %||% "0"))
      if (is.null(p) || is.na(i) || i < 0 || i > length(p$bench %||% list())) 0L else i
    })

    output$panel <- renderUI({
      p <- player(); if (is.null(p)) return(NULL)
      ns <- session$ns
      sq <- squad(p)
      who <- setNames(as.character(seq_along(sq) - 1),
                      vapply(sq, function(cr) sprintf("%s (Lv %d)", cr$name, cr$level %||% 1), ""))
      sel <- isolate(input$who); if (is.null(sel) || !(sel %in% who)) sel <- "0"
      cr <- get_cr(p, as.integer(sel))
      k <- lo_known(cr); cy <- lo_carry(cr)
      choices <- setNames(k, vapply(k, function(m) sprintf("%s: %s", lo_name(cr, m), lo_desc(cr, m)), ""))

      lessons <- lo_lessons(cr); can_learn <- lo_learnable(cr)
      learn_box <- if (lessons > 0 && length(can_learn)) {
        tagList(
          h4(sprintf("Learn a new move (%d lesson%s ready)", lessons, if (lessons == 1) "" else "s")),
          lapply(can_learn, function(m) div(class = "lo-row",
            div(div(class = "lo-name", m), div(class = "lo-tip", lo_desc(cr, m))))),
          selectInput(ns("learn_pick"), "Move to learn", choices = can_learn, width = "100%"),
          if (length(k) >= LO_KNOW)
            selectInput(ns("forget_pick"), sprintf("%s knows %d moves. Forget one:", cr$name, LO_KNOW),
                        choices = setNames(setdiff(k, "Sig"), vapply(setdiff(k, "Sig"), function(m) lo_name(cr, m), "")),
                        width = "100%"),
          actionButton(ns("learn"), "Learn it", class = "btn-sig"))
      } else if (length(can_learn)) {
        nx <- lo_next_level(cr)
        ready <- lo_drills_ready(p)
        tagList(
          div(class = "stats", if (!is.na(nx)) sprintf("Next new move at level %d.", nx)
                               else "No more level-up lessons. Professor Hoops can still teach."),
          if ((cr$level %||% 1) >= SIG_LEVEL && ready > 0)
            actionButton(ns("buy"), sprintf("Use a drill to learn a move now (%d drill%s ready)",
                                             ready, if (ready == 1) "" else "s"), class = "btn-sig")
          else if ((cr$level %||% 1) >= SIG_LEVEL)
            div(class = "lo-tip", "Or use a coach lab drill on a new move. Finish a game to earn one."))
      } else div(class = "stats", sprintf("%s knows every move.", cr$name))

      tagList(
        selectInput(ns("who"), "Creature", choices = who, selected = sel, width = "100%"),
        div(class = "stats", sprintf("Knows %d of %d moves. Carrying %d.", length(k), LO_KNOW, length(cy))),
        checkboxGroupInput(ns("carry"), sprintf("Moves to carry (pick %d)", min(LO_CARRY, length(k))),
                           choices = choices, selected = cy, width = "100%"),
        actionButton(ns("save"), "Save loadout"),
        hr(),
        learn_box)
    })
    output$msg <- renderUI(if (nzchar(msg())) div(class = "lo-msg", msg()))

    observeEvent(input$who, msg(""), ignoreInit = TRUE)

    observeEvent(input$save, {
      p <- player(); i <- slot(); cr <- get_cr(p, i)
      r <- lo_set_carry(cr, input$carry)
      msg(r$msg)
      if (!identical(r$cr, cr)) set_player(put_cr(p, i, r$cr))
    })
    observeEvent(input$learn, {
      p <- player(); i <- slot(); cr <- get_cr(p, i)
      r <- lo_learn(cr, as.character(input$learn_pick %||% ""), input$forget_pick)
      msg(r$msg)
      if (!identical(r$cr, cr)) set_player(put_cr(p, i, r$cr))
    })
    observeEvent(input$buy, {
      p <- player(); i <- slot(); cr <- get_cr(p, i)
      r <- lo_buy_lesson(p, cr)
      msg(r$msg)
      if (isTRUE(r$ok)) {
        p2 <- r$p
        if (i == 0) { cr2 <- r$cr; for (f in COACH_FIELDS) cr2[[f]] <- p2[[f]]; set_player(cr2) }
        else { p2$bench[[i]] <- r$cr; set_player(p2) }
      }
    })
    observeEvent(input$back, { msg(""); back() })
  })
}
