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
- **Character creation:** name your own creature, pick its play style (which sets its signature move), its position (Guard, Wing or Big), a home court and a win celebration, then spend 60 stat points with coach's tips as you go. No stat can start maxed: the cap is 80, or 85 for your position's main stat, and stats keep growing as you play. Start a new game with one, or add one to your bench at any Coach Center. Two ready-made picks, Northern Static (playmaker) and Frostbite (lockdown defender), load with one tap. A created creature can reset its starting stats after two coach lab drills (one offense, one defense). Lives in its own file, `character_creation.R`
- **Coach lab drills:** Professor Hoops runs drills for any creature on your squad: shooting, ball-handling, block, steal and conditioning. You earn one drill per game you finish and can bank 3. Drills add practice (the same practice games add) and a little XP. Lives in its own file, `coach_drills.R`
- **Defense specialties:** five upgraded defensive moves, earned in the coach lab: three defense drills unlock one. Super Blocks, Super Steals, No Easy Buckets (shuts down layups and drives), Cold Front (the shooter is 10% colder on their next shot) and Rebounding King (boxes out and wins boards on both ends). A creature can know several but only one is on at a time, and it rests for 2 of your defensive trips after each use (about 10 seconds of play). Frostbite starts with Super Steals. Gym leaders follow the same rules: Splash uses Cold Front, Blur uses Super Steals. Lives in its own file, `defense_specialists.R`
- **Loadouts:** each creature knows up to 6 offense moves and carries 4 into a game, picked on the Loadout screen at the Coach Center. Five new moves to learn: Floater, Hook Shot, Fadeaway, Step-Back Three and Pump Fake, each with an edge against one defense. Levels 4, 6, 8, 10 and 12 each teach a move, and from level 3 Professor Hoops will teach one for a banked drill. Knowing 6 already means forgetting one (never the signature move). Rest and Gatorade don't take a slot. Computer teams carry the same 4 they always had (Jumper, Three, Drive and their signature move). Lives in its own file, `loadouts.R`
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

## Under the hood

- The world maps are character grids in R; each letter is a tile drawn as SVG.
- Every shot is a probability computed from the two creatures' stats, then rolled with `runif()`.
- Game state lives in Shiny `reactiveValues`; progress is saved with `saveRDS()`.
- Gym difficulty was tuned by simulating hundreds of battles in R.

## Roadmap

- 2v2 up to 5v5 using your squad
- More routes, towns and gyms
- Works offline in the browser (Shinylive) and on phones