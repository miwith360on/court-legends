# Balance simulator

Run it on your laptop from the game folder (the folder with app.R):

    Rscript balance_simulator/balance_sim.R          # full run, about 65,000 games
    Rscript balance_simulator/balance_sim.R quick    # quick check, a couple of minutes

or in RStudio: `setwd()` to the game folder, then `source("balance_simulator/balance_sim.R")`.
It needs only base R and shiny (already installed for the game). On a Mac or Linux it
uses several cores; on Windows it runs on one core, so the full run takes longer there.

It loads the real game rules from app.R and every module, so it always plays by the
current numbers. It never changes a number in the game. Everything it writes goes to
`balance_simulator/results/`:

- `balance_report.txt`: the flags and the tables in plain words.
- `creature_win_rates.png`, `head_to_head.png`, `one_move_tests.png`: the charts.
- CSV tables behind every number (`creature_league_pairs.csv`, `creature_win_rates.csv`,
  `head_to_head.csv`, `move_lab.csv`, `move_summary.csv`, `one_move_tests.csv`,
  `what_if.csv`, `what_if_moves.csv`).

The flag lines are in `BS_FLAG` near the top of balance_sim.R. The `.rscignore` file in
the game folder keeps this folder out of the shinyapps.io upload.
