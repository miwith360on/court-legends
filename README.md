# Court Legends

A Pokémon-style basketball RPG built entirely in **R + Shiny** by Qumonie Knox.

Walk around a retro tile world, battle streetballers and gym leaders in turn-based 1v1 games, level up with no stat cap, recruit wild creatures and build a squad.

<img src="screenshots/rookie-town-night.png" alt="Rookie Town after dark, with Blazehoop on the map and a notice that night creatures are out" width="340">

*Rookie Town after dark. Night creatures are out and gyms are closed until morning.*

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

## Gameplay screenshots

| 1v1: Night Owl Nia | 2v2: Pickup battle |
| --- | --- |
| <img src="screenshots/night-owl-nia-1v1.png" alt="Blazehoop beats Night Owl Nia’s Zoomander 11–6 and earns XP and coins" width="330"> | <img src="screenshots/pickup-2v2.png" alt="A pair of Blazehoops face Zoomander and Glasshog, with pass and shot options visible" width="330"> |
| Blazehoop seals the 11–6 win with a three. | Scout the opposing duo, then decide whether to shoot, drive, or pass. |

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

[`screenshots/`](screenshots/) holds the current gameplay captures. Earlier screenshots of [Blacktop City](blacktop-city.png), [Riverside](riverside.png), and [Riverside Gym](riverside-gym.png) are still available. [`.gitignore`](.gitignore) keeps local files out of Git, and [`README.md`](README.md) is the page you’re reading.

## Under the hood

- The world maps are character grids in R; each letter is a tile drawn as SVG.
- Every shot is a probability computed from the two creatures' stats, then rolled with `runif()`.
- Game state lives in Shiny `reactiveValues`; progress is saved with `saveRDS()`.
- Gym difficulty was tuned by simulating hundreds of battles in R.

## Roadmap

**Current build: v1.16 (Dec. 17, 2026).** The Game Boy battle look, evolutions, league and playoffs, weight room, and both stages of the living world are in. Night battles are part of this build. **Next up: new creatures.**

### Completed

- **Core game:** Explore Rookie Town, Route 1, Blacktop City, Route 2, and Riverside. Two gyms, a gear shop, and Coach Centers are open.
- **Basketball and progression:** Play 1v1 and squad 2v2, recruit a squad of up to six, and earn XP with no stat cap. Defense, rebounds, signature moves, coins, gear, and consumables are in.
- **Build your own creature:** Choose your playstyle and starting stats. Train at the Coach Lab and weight room, earn defensive specialties, swap move loadouts, and choose whether to evolve at levels 10 and 25.
- **Rivals and opponents:** The Rival File tracks how you play and what your rivals remember. Opponents have different playstyles and can read your habits. 2v2 partners can make their own calls.
- **Living world, stages 1 and 2:** A local clock drives day and night, gym hours, and night-only encounters. In-game rain can close outdoor courts. Trainers roam, play each other, level up, and make the Coach Center news board.
- **Season and playoffs:** The Riverside League Office runs a 10-week season with CPU teams and a top-four playoff.
- **Presentation:** The Player Stats screen shows your record and growth. 1v1 and 2v2 have a switchable Game Boy-style battle view, including a night palette. AI assistance is credited in-game.
- **Play and saves:** The Shiny build supports laptop and phone play, including touch controls, save slots, autosave, and cloud sync between devices.

### Next up

- Add **Swatodile** (crocodile/alligator center), **Roodunk** (kangaroo dunker), **Slidewing** (penguin defender), and **Twisterhoop** (wind-themed creature).
- Build on the night update with dawn and dusk encounters and glowing streetlights.

### 2027 development plan

Target windows are tentative and may move as features are tested.

| Target | Planned work |
|---|---|
| **February** | Automate tests and Shiny deployments from GitHub. |
| **February–March** | Move cloud saves from Google Sheets to Supabase/Postgres and add player accounts. |
| **March** | Build a balance simulator to flag overpowered moves and matchups. |
| **April** | Add ghost battles so friends can play against a squad that uses your habits. |
| **April–May** | Add live, turn-based online PvP. |
| **May** | Add a ranked ladder for online games. |
| **June** | Show live win probability during games. |
| **June–July** | Add shot charts for each creature. |
| **July** | Add a public league stats page. |
| **July–August** | Add possession-by-possession replays. |
| **August** | Explore real local weather and more indoor courts as alternatives in bad weather. |
| **August–September** | Extend the living world to simulate a full season while you’re away. |
| **September** | Generate new routes between towns. |
| **October** | Add push notifications and animate the handheld-style sprites. |
| **November** | Work on offline browser play with webR. |
| **November–December** | Polish one web app across desktop, phone, and tablet. |
| **December** | Add clean, game-only rival and gym-leader trash talk. |

### Ideas for later

- **More ways to play:** wild 2v2 pickup crews, seasonal draft nights, three-point and dunk contests, 2v2 combo plays, and pregame plans.
- **More depth:** Court types, creature type matchups, rare hot streaks and and-ones, rival grudges, rotating gear, and a legendary creature quest.
- **More reasons to come back:** Trophies and achievements, a Scout Book, a Hall of Fame, and a shareable highlight mixtape.
- **Sharing and upkeep:** Explore an itch.io release, share development updates on r/rstats and LinkedIn, and keep package versions and backups documented.
