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

## What’s in the repo

Start with [`app.R`](app.R) to run the game. It connects the maps, basketball rules, menus, squad management, and saves. The other R files are modules loaded by the app, not separate programs to run.

### World and battles

| File | What it does |
|---|---|
| [`living_world.R`](living_world.R) | Runs the day/night cycle, gym hours, and in-game weather using the player’s local clock. Glasshog and Zoomander come out at night, rain can close outdoor courts, and battles change appearance after dark. |
| [`roaming_trainers.R`](roaming_trainers.R) | Lets trainers move between towns and routes, challenge you, and play each other. They can gain XP and evolve, and the Coach Center news board catches you up on their results. |
| [`gameboy_battle.R`](gameboy_battle.R) | Draws the handheld-style 1v1 and 2v2 battle screens, including pixel sprites, stamina bars, play-by-play text, and a darker night palette. The Classic and Game Boy views use the same battle rules. |
| [`league.R`](league.R) | Runs a 10-week regular season, tracks standings, and seeds the top four teams into the playoffs. Teams compete for a championship trophy and rewards. |

### Creatures and progression

| File | What it does |
|---|---|
| [`character_creation.R`](character_creation.R) | Lets you create a custom creature with a name, playstyle, position, home court, celebration, and starting stats. |
| [`coach_drills.R`](coach_drills.R) | Runs Coach Lab practice. Finished games earn drill sessions you can spend on skills such as shooting, ball handling, blocking, steals, or conditioning. |
| [`defense_specialists.R`](defense_specialists.R) | Adds unlockable defensive specialties such as Super Blocks and Super Steals, with stamina costs and cooldowns where applicable. |
| [`loadouts.R`](loadouts.R) | Manages learned offensive moves and lets you choose the four you bring into a game. |
| [`weight_room.R`](weight_room.R) | Adds strength training, bulking, and slimming. Strength and weight affect contact finishes and rebounding, so build choices matter on the court. |
| [`evolutions.R`](evolutions.R) | Handles optional evolutions at levels 10 and 25, including new names, looks, and stat boosts. |

[`blacktop-city.png`](blacktop-city.png), [`riverside.png`](riverside.png), and [`riverside-gym.png`](riverside-gym.png) are screenshots for this page. [`.gitignore`](.gitignore) keeps local files out of Git, and [`README.md`](README.md) is the page you’re reading.

## Under the hood

- The world maps are character grids in R; each letter is a tile drawn as SVG.
- Every shot is a probability computed from the two creatures' stats, then rolled with `runif()`.
- Game state lives in Shiny `reactiveValues`; progress is saved with `saveRDS()`.
- Gym difficulty was tuned by simulating hundreds of battles in R.

## Roadmap

- 2v2 up to 5v5 using your squad
- More routes, towns and gyms
- Works offline in the browser (Shinylive) and on phones