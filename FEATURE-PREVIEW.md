# Court Legends feature preview

This branch extends v1.17 without changing the existing art direction or Living AI World files. It remains 1v1 and 2v2 only.

- Route encounters: Swatodile, Roodunk, Slidewing and Twisterhoop. Crownstorm can appear on Route 2 after dark once both gym badges are earned, and uses normal recruitment.
- Scout Book and Trophy Case: open Player Stats; new encounters and wins get logged after completed games.
- Courts and tip-off: select a plan on the map or in the Coach Center; dry park, rainy park, blacktop, and hardwood modifiers apply in 1v1 and 2v2. Contact finishes can earn an and-one.
- 2v2: named pickup crews and optional combo plays, available in Classic and Game Boy views when the receiver knows the move and both have stamina.
- Coach Center: try a three-point or dunk contest, or draft one available prospect during the draft window. Simulated CPU picks affect the available pool, not CPU league rosters.
- Coach Notebook: dialogue-only grudges, cosmetic accessory labels, and saved or downloadable text highlights from recent games. This is a text reel, not video.

## Run locally without risking the live app

Open this branch in a separate folder and use RStudio's Run App on `app.R`. Copy an old save into that separate folder if you want to test it, leaving the original save intact. The live Shiny app is not deployed from this branch by this change.

Module checks: `Rscript tests/cl_court_play_test.R`, `Rscript tests/cl_events_smoke.R`, `Rscript tests/test-cl-duo.R`, and `Rscript tests/cl_preview_smoke.R`.
