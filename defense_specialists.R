# ============================================================
# Court Legends  -  Defense specialists (its own module)
#
# Five defensive specialties. Each one is a stronger version of a normal
# defense (Contest, Block or Steal):
#   Super Blocks     a bigger block: stuffs drives, bothers jumpers too
#   Super Steals     better odds to take the ball, and a miss costs you less
#   No Easy Buckets  walls off the paint: layups and drives get much harder
#   Cold Front       a chilly contest: this shot is harder, and so is their next one
#   Rebounding King  box out: they can't get an offensive rebound. Always on:
#                    better odds to grab your own misses, worse for theirs
#
# Rules (the same for you and for the AI):
#   - One specialty per creature at a time. You can earn more than one,
#     then pick which one is on before a game (never during one).
#   - After you use it, it recharges over your team's next 2 defensive
#     possessions (DS_COOLDOWN). Battles are turn-based, so the cooldown
#     counts possessions, not seconds. 2 possessions is about 10 seconds of play.
#   - It costs stamina like any defense, and you can't use it when you're too tired.
#
# How you earn one: defense drills in the coach lab (coach_drills.R).
# Every 3 defense drills (block or steal) earns one specialty. Offense drills
# don't count. Frostbite, the ready-made defender, starts with Super Steals.
#
# The AI: gym leaders and the Bash Brothers each have one specialty, under the
# same rules (one at a time, same cooldown, same stamina). Everyone else has none.
#
# app.R loads this file inside tryCatch. If it breaks, the game still runs
# without specialties (the button and the screen just don't show).
# ============================================================

DS_SPECIALISTS <- list(
  blocks = list(
    name = "Super Blocks", base = "Block", cost = 15,
    desc = "A bigger block. Drives get stuffed and jumpers get bothered too.",
    # normal Block: Jumper -15%, Three -5%, Drive -25%
    dmod = c(Jumper = -0.22, Three = -0.10, Drive = -0.35, Sig = -0.22)),
  steals = list(
    name = "Super Steals", base = "Steal", cost = 15,
    desc = "Quick hands: half again the steal odds, and a miss leaves them less open.",
    # normal Steal: up to 45%, and a miss gives them +10%
    steal_boost = 1.5, steal_cap = 0.55, gamble = 0.05),
  buckets = list(
    name = "No Easy Buckets", base = "Contest", cost = 12,
    desc = "Walls off the paint. Layups and drives get much harder, jumpers a little.",
    # normal Contest: Jumper/Three -10%, Drive -4%
    dmod = c(Jumper = -0.06, Three = -0.05, Drive = -0.30), sig_drive = -0.22, sig_shot = -0.06),
  cold = list(
    name = "Cold Front", base = "Contest", cost = 12,
    desc = "A chilly contest: -10% on this shot, and the shooter's next shot is -10% too.",
    dmod = c(Jumper = -0.10, Three = -0.10, Drive = -0.04, Sig = -0.08), chill = 0.10),
  boards = list(
    name = "Rebounding King", base = "Contest", cost = 10,
    desc = "Box out: a light contest, and they can't get an offensive rebound. Always on: +8% on your own misses, -5% on theirs.",
    dmod = c(Jumper = -0.05, Three = -0.05, Drive = -0.03, Sig = -0.03), no_oreb = TRUE,
    oreb_for = 0.08, oreb_against = -0.05)
)
DS_COOLDOWN  <- 2   # your team's defensive possessions before it's ready again
DS_DRILLS    <- 3   # defense drills for each specialty
DS_PREFIX    <- "ds_"

# AI: which trainers get a specialty (trainer or 2v2 id -> keys)
DS_CPU <- list(X = "cold", K = "steals", D = c("blocks", "boards"))
DS_CPU_USE <- list(match = 0.8, other = 0.35)   # how often the AI reaches for it

# ---- Who has what --------------------------------------------------
ds_key_of <- function(id) {
  if (is.null(id) || length(id) != 1 || is.na(id)) return(NULL)
  k <- sub(paste0("^", DS_PREFIX), "", as.character(id))
  if (startsWith(as.character(id), DS_PREFIX) && k %in% names(DS_SPECIALISTS)) k else NULL
}
ds_id <- function(k) paste0(DS_PREFIX, k)
# A specialist move id ("ds_blocks") -> its rules, or NULL for anything else
ds_spec <- function(id) { k <- ds_key_of(id); if (is.null(k)) NULL else DS_SPECIALISTS[[k]] }

ds_earned <- function(cr) intersect(as.character(cr$ds_earned %||% character(0)), names(DS_SPECIALISTS))
ds_active <- function(cr) {
  a <- cr$ds_active
  if (is.null(a) || length(a) != 1 || !(a %in% ds_earned(cr))) NULL else a
}
# Specialties this creature may hold: 1 for every 3 defense drills, plus any it started with
ds_allowed <- function(cr) floor((cr$cd_def_total %||% 0) / DS_DRILLS) + (cr$ds_free %||% 0)
ds_can_learn <- function(cr) ds_allowed(cr) > length(ds_earned(cr)) && length(ds_earned(cr)) < length(DS_SPECIALISTS)
ds_drills_to_next <- function(cr) {
  t <- cr$cd_def_total %||% 0
  DS_DRILLS - (t %% DS_DRILLS)
}

# Learn one (only if a drill slot is open). The first one learned switches on.
ds_learn <- function(cr, k) {
  if (!(k %in% names(DS_SPECIALISTS)) || k %in% ds_earned(cr) || !ds_can_learn(cr)) return(cr)
  cr$ds_earned <- c(ds_earned(cr), k)
  if (is.null(ds_active(cr))) cr$ds_active <- k
  cr
}
# Switch which one is on. Only one at a time, so this replaces the old one.
ds_equip <- function(cr, k) {
  if (is.null(k) || identical(k, "none")) { cr$ds_active <- NULL; return(cr) }
  if (k %in% ds_earned(cr)) cr$ds_active <- k
  cr
}

# ---- In a battle -----------------------------------------------------
# Clear battle-only state (cooldown, Cold Front's chill) at tip-off
ds_fresh <- function(cr) { cr$ds_cool <- 0; cr$chill <- NULL; cr }

# The move id to play right now, or NULL (none on, recharging, or too tired)
ds_ready <- function(cr) {
  k <- ds_active(cr)
  if (is.null(k)) return(NULL)
  if ((cr$ds_cool %||% 0) > 0) return(NULL)
  if ((cr$stamina %||% 0) < DS_SPECIALISTS[[k]]$cost) return(NULL)
  ds_id(k)
}
# After each of your team's defensive possessions: start the cooldown if it
# was used, otherwise count it down
ds_tick <- function(cr, used = FALSE) {
  if (is.null(ds_active(cr))) return(cr)
  cr$ds_cool <- if (isTRUE(used)) DS_COOLDOWN else max(0, (cr$ds_cool %||% 0) - 1)
  cr
}

# How a specialty changes the shot (negative = harder for the shooter)
ds_def_mod <- function(sp, off_move, att) {
  d <- sp$dmod
  if (is.null(d)) return(0)
  if (off_move %in% names(d) && !(off_move == "Sig" && !is.null(sp$sig_drive))) return(d[[off_move]])
  # signature or any other special move: speed moves count as drives
  stat <- if (off_move == "Sig") sig_moves[[kind_of(att)]]$stat %||% "shooting" else "shooting"
  if (!is.null(sp$sig_drive)) return(if (identical(stat, "speed")) sp$sig_drive else sp$sig_shot)
  d[["Sig"]] %||% if (identical(stat, "speed")) d[["Drive"]] else d[["Jumper"]]
}

# Rebounding King's always-on part: odds change for the offensive rebound
ds_oreb_mod <- function(att, def) {
  a <- ds_active(att); d <- ds_active(def)
  (if (!is.null(a)) DS_SPECIALISTS[[a]]$oreb_for %||% 0 else 0) +
    (if (!is.null(d)) DS_SPECIALISTS[[d]]$oreb_against %||% 0 else 0)
}

# The AI's defense: sometimes trade its normal pick for its specialty
ds_cpu_def <- function(cpu, pick) {
  id <- ds_ready(cpu)
  if (is.null(id) || identical(as.character(pick), "Rest")) return(pick)
  sp <- ds_spec(id)
  odds <- if (identical(as.character(pick), sp$base)) DS_CPU_USE$match else DS_CPU_USE$other
  if (runif(1) >= odds) return(pick)
  out <- id
  attr(out, "think") <- attr(pick, "think")
  out
}
# Give an AI creature its trainer's specialty (one at a time, like everyone)
ds_cpu_setup <- function(cpu, trainer_id = NULL, which = 1) {
  ks <- DS_CPU[[as.character(trainer_id %||% "")]]
  if (is.null(ks)) return(ds_fresh(cpu))
  k <- ks[min(which, length(ks))]
  cpu$ds_earned <- k; cpu$ds_active <- k
  ds_fresh(cpu)
}

# Ready-made creatures that start with one (Frostbite: Super Steals)
DS_PRESET_GIFTS <- list(frostbite = "steals")
ds_on_new <- function(cr) {
  k <- DS_PRESET_GIFTS[[as.character(cr$cc_preset %||% "")]]
  if (is.null(k) || k %in% ds_earned(cr)) return(cr)
  cr$ds_free <- (cr$ds_free %||% 0) + 1
  ds_learn(cr, k)
}

# ---- Lines and buttons for app.R --------------------------------------
ds_label <- function(k) {
  sp <- DS_SPECIALISTS[[k]]
  sprintf("\u2744 %s (-%d stamina, then recharges)", sp$name, sp$cost)
}
ds_button <- function(cr, id = "df_Spec") {
  k <- ds_active(cr)
  if (is.null(k)) return(NULL)
  actionButton(id, ds_label(k), class = "btn-def btn-spec")
}
# Shown under the defense prompt while it recharges or you're too tired
ds_status_line <- function(cr) {
  k <- ds_active(cr)
  if (is.null(k)) return(NULL)
  sp <- DS_SPECIALISTS[[k]]
  n <- cr$ds_cool %||% 0
  if (n > 0) return(sprintf("%s recharges after %d more defensive possession%s.", sp$name, n, if (n == 1) "" else "s"))
  if ((cr$stamina %||% 0) < sp$cost) return(sprintf("%s needs %d stamina.", sp$name, sp$cost))
  NULL
}
ds_hub_line <- function(cr) {
  k <- ds_active(cr)
  if (!is.null(k)) return(sprintf("Defense specialty: %s (on)", DS_SPECIALISTS[[k]]$name))
  if (ds_can_learn(cr)) return("Defense specialty: ready to learn at the coach lab")
  sprintf("Defense specialty: none yet (%d more defense drill%s)", ds_drills_to_next(cr),
          if (ds_drills_to_next(cr) == 1) "" else "s")
}
# What Professor Hoops says after a drill that earns one
ds_unlock_line <- function(before, after) {
  if (!ds_can_learn(before) && ds_can_learn(after))
    sprintf("Professor Hoops: That's %d defense drills. %s has earned a defense specialty! Pick it under Defense specialties.",
            DS_DRILLS * floor((after$cd_def_total %||% 0) / DS_DRILLS), after$name)
  else character(0)
}

# ---- Screen: Defense specialties -------------------------------------
ds_css <- "
.ds .ds-row { border-top: 1px solid #2d333d; padding: 10px 0; display: flex; gap: 8px;
              align-items: center; justify-content: space-between; }
.ds .ds-name { font-weight: 700; font-size: 15px; }
.ds .ds-on { color: #3fb950; font-size: 12px; font-weight: 700; }
.ds .ds-tip { color: #9aa4b2; font-size: 12px; }
.ds .ds-row .btn { margin: 0; flex-shrink: 0; min-width: 76px; }
.ds .ds-msg { color: #3fb950; font-size: 13px; margin-top: 6px; }
.ds select { font-size: 16px; }
.btn-spec { border-color: #7fd3ff !important; color: #7fd3ff !important; }
"

ds_ui <- function(id) {
  ns <- NS(id)
  div(class = "ds", tags$style(HTML(ds_css)),
      div(class = "card",
          div(class = "who", "Coach lab  |  Defense specialties"),
          h3("Defense specialties"),
          div(class = "ds-tip", sprintf(
            "Every %d defense drills (block or steal) earns one. A creature can have one on at a time, and it recharges over %d defensive possessions after you use it.",
            DS_DRILLS, DS_COOLDOWN)),
          uiOutput(ns("panel")),
          uiOutput(ns("msg"))),
      actionButton(ns("back"), "Back", class = "btn-quiet"))
}

ds_server <- function(id, player, set_player, back) {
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
      earned <- ds_earned(cr); on <- ds_active(cr); can <- ds_can_learn(cr)
      rows <- lapply(names(DS_SPECIALISTS), function(k) {
        sp <- DS_SPECIALISTS[[k]]
        btn <- if (identical(on, k)) {
          tags$button(class = "btn btn-quiet",
                      onclick = sprintf("Shiny.setInputValue('%s', 'none', {priority:'event'})", ns("equip")), "Turn off")
        } else if (k %in% earned) {
          tags$button(class = "btn",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'})", ns("equip"), k), "Turn on")
        } else if (can) {
          tags$button(class = "btn btn-sig",
                      onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority:'event'})", ns("learn"), k), "Learn")
        } else NULL
        div(class = "ds-row",
            div(div(class = "ds-name", sp$name,
                    if (identical(on, k)) span(class = "ds-on", "  ON")
                    else if (k %in% earned) span(class = "ds-tip", "  learned")),
                div(class = "ds-tip", sprintf("%s  -%d stamina.", sp$desc, sp$cost))),
            btn)
      })
      status <- if (can) sprintf("%s can learn a specialty now. Pick one below.", cr$name)
                else if (length(earned) >= length(DS_SPECIALISTS)) sprintf("%s has learned all of them.", cr$name)
                else sprintf("%s: %d defense drill%s to the next specialty (%d done).", cr$name,
                             ds_drills_to_next(cr), if (ds_drills_to_next(cr) == 1) "" else "s", cr$cd_def_total %||% 0)
      tagList(
        selectInput(ns("who"), "Creature", choices = who, selected = sel, width = "100%"),
        div(class = "stats", status),
        rows)
    })
    output$msg <- renderUI(if (nzchar(msg())) div(class = "ds-msg", msg()))

    observeEvent(input$learn, {
      p <- player(); i <- slot(); cr <- get_cr(p, i)
      k <- as.character(input$learn)
      cr2 <- ds_learn(cr, k)
      if (identical(cr2, cr)) return()
      msg(sprintf("%s learned %s%s.", cr$name, DS_SPECIALISTS[[k]]$name,
                  if (identical(ds_active(cr2), k)) " and it's on" else ". Turn it on whenever you want"))
      set_player(put_cr(p, i, cr2))
    })
    observeEvent(input$equip, {
      p <- player(); i <- slot(); cr <- get_cr(p, i)
      k <- as.character(input$equip)
      cr2 <- ds_equip(cr, k)
      if (identical(cr2, cr)) return()
      msg(if (identical(k, "none")) sprintf("%s's specialty is off.", cr$name)
          else sprintf("%s is on for %s. Only one can be on at a time.", DS_SPECIALISTS[[k]]$name, cr$name))
      set_player(put_cr(p, i, cr2))
    })
    observeEvent(input$back, { msg(""); back() })
  })
}
