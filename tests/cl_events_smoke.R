# Run from the repository root with Rscript tests/cl_events_smoke.R
source("cl_events.R")
SQUAD_MAX <- 6L
p <- list(league = list(season=1L, week=1L, phase="season"), bench=list(),
          shooting=80, speed=72, max_stamina=100, coins=0L)
set.seed(13)
p <- cl_ev_offer(p, letters[1:6])
d <- p$cl_events$draft
stopifnot(length(d$cpu) == 2L, length(d$options) == 3L,
          length(intersect(d$cpu, d$options)) == 0L,
          identical(cl_ev_offer(p, letters[1:6]), p))
p <- cl_ev_pick(p, d$options[1L], function(k) list(name=k))
stopifnot(length(p$bench) == 1L, identical(p$bench[[1]]$name, d$options[1L]),
          identical(cl_ev_pick(p, d$options[2L], identity), p))
late <- p
late$league$week <- 2L
stopifnot(identical(cl_ev_offer(late, letters[1:6]), late))
p <- cl_ev_start(p,"three")
for (i in 1:5) p <- cl_ev_attempt(p, TRUE, 0)
stopifnot(p$cl_events$contest$score == 15L, p$cl_events$best$three == 15L,
          p$coins == 25L, identical(cl_ev_attempt(p), p))
p <- cl_ev_start(p,"dunk")
for (i in 1:5) p <- cl_ev_attempt(p, FALSE, 1)
stopifnot(p$cl_events$best$dunk == 0L, p$coins == 25L)
cat("Court Legends event smoke tests passed\n")
