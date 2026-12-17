# Court Legends

A Pokémon-style basketball RPG built entirely in **R + Shiny** by Qumonie Knox.

Walk around a retro tile world, battle streetballers and gym leaders in turn-based 1v1 games, level up with no stat cap, recruit wild creatures and build a squad.

![Blacktop City](blacktop-city.png)

## How to play

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. In the RStudio Console run `install.packages("shiny")` once.
3. Open `app.R` and click **Run App**, or run `shiny::runApp("path/to/court-legends")`.

**Controls:** arrow keys or WASD to walk, Space or Enter to talk. There's also an on-screen D-pad.

## Features

- **Overworld:** Rookie Town, Route 1, Blacktop City, Route 2 and Riverside, with tall grass for wild battles
- **Turn-based basketball battles:** offense (Jumper, Three, Drive, signature moves) and defense (Contest, Block, Steal), with rebounds and stamina
- **Two gyms:** Splash (shooting) and Blur (speed), each with its own playstyle to read and a badge to earn
- **Progression with no cap:** stats grow from what you practice; each point costs more the higher it gets
- **Recruiting and squad:** beat wild creatures, try to recruit them, swap your active creature at any Coach Center
- **Coins and gear shop:** Speed Shoes, Shooter Sleeve, Lockdown Gloves, Headband, Gatorade
- **Save files:** progress saves automatically after every battle
- **Game Boy battle look:** 1v1 and 2v2 battles drawn like an old Game Boy game, with pixel sprites and a typing text box (`gameboy_battle.R`). Switch between it and the classic look from the Coach Center or under any battle
- **Evolutions:** every creature evolves twice, at Lv 10 and Lv 25 (Blazehoop to Infernodunk to Novablaze, and so on), with a jump in stats and a new look. You choose Evolve or Not yet after a battle, or evolve later from the Coach Center. CPU creatures evolve at the same levels (`evolutions.R`)
- **Legends League:** sign up at the League Office in Riverside for a 10-week season against five CPU teams (1v1, first to 11, with your active creature). The other teams play their games out with the same battle engine, so the standings move every week. The top 4 make the playoffs: semifinals, then a Final to 15. Win it all for a trophy and coins, then start the next season (`league.R`)
- **Living world:** the game runs on your own clock (your phone's or computer's time zone). Night creatures (Glasshog, Zoomander) only come out from 8 PM to 6 AM and sleep through the day; day creatures sleep at night. Gyms open at 8 AM and close at 10 PM. The sky changes every 3 hours, and rain closes the outdoor courts (The Cage and Rookie Town's court), so those games move indoors (`living_world.R`)
- **Roaming trainers:** a crew of seven trainers walks the towns and routes on their own and calls you out when they spot you (say "Not now" if you're busy). They play each other every half hour while their creatures are awake, with the same battle engine and XP rules as you, so they level up and evolve even while you're away. Check the news board at the Coach Center, and your rival keeps training too (`roaming_trainers.R`)

## Creatures

| Creature | Style | Signature move |
|---|---|---|
| Blazehoop | Shooter | Deep Three (4 pts) |
| Dunkadon | Big defender | Posterizer (drains stamina) |
| Swishtail | Fast slasher | Ankle Breaker (ignores defense) |
| Rimrattler | All-rounder (wild) | Bank Shot |
| Glasshog | Rebounder (wild) | Putback Slam |
| Zoomander | Speedster (wild) | Blur Step |

![Riverside](riverside.png)

![Riverside Gym](riverside-gym.png)

## Under the hood

- The world maps are character grids in R; each letter is a tile drawn as SVG.
- Battle sprites are 40x40 pixel grids in R, drawn as SVG the same way.
- Every shot is a probability computed from the two creatures' stats, then rolled with `runif()`.
- Game state lives in Shiny `reactiveValues`; progress is saved with `saveRDS()`.
- Gym difficulty was tuned by simulating hundreds of battles in R.

## Roadmap

- 2v2 up to 5v5 using your squad
- More routes, towns and gyms
- Works offline in the browser (Shinylive) and on phones