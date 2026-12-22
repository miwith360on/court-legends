# AI rival training

The brain behind the Champions City final boss. Initial setup only: we tune it later.

- `train_ai_rival.R`: self-play training. Run it on your laptop from the game folder:
  `Rscript ai_rival_training/train_ai_rival.R` (short test: 40 batches x 64 games),
  or `Rscript ai_rival_training/train_ai_rival.R 200 64` for a longer run.
  It uses torch when installed (`install.packages("torch")`), and a plain R version
  of the same network otherwise. It writes `ai_rival_brain.rds` in the game folder.
- `training_log.csv`: win rate at each check-up.
- `win_rate.png`: the chart of that log.

This folder is training only. `.rscignore` keeps it out of the shinyapps.io upload,
so the live game never needs torch. The game reads `ai_rival_brain.rds` through
`ai_rival.R`, which is base R.
