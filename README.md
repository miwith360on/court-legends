# Court Legends

A Pokémon-style basketball RPG built entirely in **R + Shiny** by Qumonie Knox.

Walk around a retro tile world, battle streetballers and gym leaders in turn-based basketball, level up, recruit wild creatures, evolve them, and run a full league season. It plays in any browser on a laptop or phone.

**Play it now:** https://7qi9pl-qumonie-knox.shinyapps.io/court-legends/

<img src="screenshots/rookie-town-night.png" alt="Rookie Town at 9:30 PM with an even dark-blue night tint, the clock bar and a welcome message" width="340">

*Rookie Town at 9:30 PM. The game runs on your real local clock, so night falls when it does for you.*

## Who it's for

Everybody. It's easy to pick up and goes as deep as you want. A kid can just walk around and play games. A grown-up can dig into types, stats, builds and the league. No violence, nothing scary.

## How to play

**In a browser:** open the link above. Your progress saves automatically, and cloud sync lets the same save follow you between your laptop and phone.

**On your own computer:**

1. Install [R](https://cran.r-project.org/) and [RStudio](https://posit.co/download/rstudio-desktop/).
2. In the RStudio Console, run `install.packages(c("shiny", "jsonlite", "curl"))` once.
3. Open `app.R` and click **Run App**, or run `shiny::runApp("path/to/court-legends")`.

**Controls:** arrow keys or WASD to walk, Space or Enter to talk. On a phone, use the on-screen D-pad and A button.

## Screenshots

| Game Boy look, daytime | Game Boy look, night |
| --- | --- |
| <img src="screenshots/gameboy-battle-day.png" alt="Game Boy style battle: Blazehoop vs Swiftclaw with move buttons for Jumper, Three, Drive, Deep Three, Rest and Gatorade" width="330"> | <img src="screenshots/gameboy-battle-night.png" alt="The same battle screen in darker night shades: Blazehoop vs Blurmander, with defense buttons" width="330"> |
| Pick a shot. Every move shows its points and stamina cost. | After 8 PM the battle screen switches to darker night shades. |

| Hall of Fame | Gear shop |
| --- | --- |
| <img src="screenshots/hall-of-fame.png" alt="Hall of Fame card with a retired No. 26 Phantomtail banner showing its career record, best game and trophies" width="330"> | <img src="screenshots/gear-shop-rare-item.png" alt="Gear shop with quick-buy Gatorade buttons and today's rare item, a Scouting report for 300 coins" width="330"> |
| Retire a legend's jersey. Its banner hangs in the Coach Center for good. | Quick-buy Gatorade, plus one rare item a day that changes at 8 AM. |

| 1v1: Night Owl Nia | 2v2: Pickup battle |
| --- | --- |
| <img src="screenshots/night-owl-nia-1v1.png" alt="Blazehoop beats Night Owl Nia's Zoomander 11–6 and earns XP and coins" width="330"> | <img src="screenshots/pickup-2v2.png" alt="A pair of Blazehoops face Zoomander and Glasshog, with pass and shot options visible" width="330"> |
| Blazehoop seals the 11–6 win with a three. | Scout the other duo, then shoot, drive, or pass. |

## Features

- **Overworld:** Rookie Town, Route 1, Blacktop City, Route 2, Riverside, Route 3 (the lakeside boardwalk), Route 4 (the road to Champions City, behind a checkpoint that needs both badges, with the Warehouse by the road) and Champions City (Summit Arena for the third badge, then the Champions Gauntlet), with tall grass for wild battles.
- **Turn-based basketball:** Jumper, Three, Drive and signature moves on offense; Contest, Block and Steal on defense. Rebounds and stamina matter every trip.
- **On Fire:** hit 3 threes in a row and you get the ball again. The CPU plays by the same rule.
- **Type matchups:** six types on a wheel (Fire > Ice > Water > Earth > Volt > Wind > Fire). Shots against a type you beat are 6% more likely to go in.
- **1v1 and 2v2**, with a switchable **Game Boy look** and a night palette.
- **Online 1v1 (first version):** host a game for a 6-character room code, a friend joins with it, you both see each other's creature in the lobby, then play a live battle where each of you picks a move and the possession plays out once both are in. Same rules as single player. No XP or coins from online games yet.
- **Gyms and badges:** Splash (shooting) and Blur (speed), each with its own playstyle to read.
- **Build your creature:** create your own, train at the Coach Lab and weight room, unlock defense specialties, swap move loadouts, and evolve at levels 10 and 25.
- **League season:** a 10-week season against CPU teams, then a top-four playoff for the trophy.
- **Living world:** a real clock drives day and night, gym hours, night-only creatures and rain. Roaming trainers travel, play each other and level up while you're away.
- **Gear shop:** gear, Gatorade, and one rare item a day (Extra stamina, Move scroll, Lucky headband, Hot hand charm, Scouting report).
- **Hall of Fame:** retire a creature at Lv 25 or after 100 wins and hang its jersey for good.
- **Saves:** three save slots, autosave, export/import codes and cloud sync.

## Creatures

| Creature | Type | Style | Signature move | Evolves into |
|---|---|---|---|---|
| Blazehoop | Fire | Shooter | Deep Three (4 pts) | Infernodunk → Novablaze |
| Dunkadon | Earth | Big defender | Posterizer (drains stamina) | Slamodon → Titanodon |
| Swishtail | Wind | Fast slasher | Ankle Breaker (ignores defense) | Swiftclaw → Phantomtail |
| Rimrattler | Water | All-rounder (wild) | Bank Shot | Rimviper → Kingrattle |
| Glasshog | Ice | Rebounder (wild, night) | Putback Slam | Boardboar → Tuskquake |
| Zoomander | Volt | Speedster (wild, night) | Blur Step | Blurmander → Warpmander |

## What's in the repo

Start with [`app.R`](app.R) to run the game. It connects the maps, basketball rules, menus, squad and saves. The other R files are modules the app loads, not separate programs. Each one can be removed and the game still runs without that feature.

### World and battles

| File | What it does |
|---|---|
| [`living_world.R`](living_world.R) | Day and night, gym hours and weather from the player's local clock. Night creatures come out after 8 PM, rain or snow can close outdoor courts (the real sky with `live_weather.R`), and maps and battles go dark at night. |
| [`route3.R`](route3.R) | Route 3, the lakeside boardwalk south of Riverside: a training gym, the windy pier court, the Boardwalk Crew, Toll Bridge Tess and Bait Shop Bea's dock stand. |
| [`route4.R`](route4.R) | Route 4, the road to Champions City: the checkpoint gate (both badges), wild creatures Lv 20 to 30 and three veteran trainers. Needs route3.R. |
| [`champions_city.R`](champions_city.R) | Champions City: Summit Arena (Gym Leader Roar, the Lockdown Badge and the loudest crowd), the Champions Gauntlet (four games back to back, ending with Champion Echo), the credits for a new Champion, and the city's own Coach Center and Gear shop. Needs route4.R. Echo uses ai_rival.R's brain when it's there. |
| [`warehouse.R`](warehouse.R) | The Warehouse on Route 4: a dim indoor gym where every steal try is easier, for both sides. Pickpocket Pia, Forklift Frank and Night Shift Nyla run it. Concrete floor, gym hours. Needs route4.R. |
| [`roaming_trainers.R`](roaming_trainers.R) | Trainers move between towns and routes, challenge you and play each other. The Coach Center news board catches you up. |
| [`gameboy_battle.R`](gameboy_battle.R) | The handheld-style 1v1 and 2v2 battle screens, with pixel sprites, stamina bars and a night palette. |
| [`creature_sprites.R`](creature_sprites.R) | Game Boy pixel art for the seven new creatures: Swatodile's croc scutes and tail, Chargeback's rhino horn, Roodunk's ears and pouch, Slidewing's flippers, Twisterhoop's wind tail, Nightswipe's fox ears and tail, and Box Out sitting in its cardboard box. Needs new_creatures.R. |
| [`creature_evolutions.R`](creature_evolutions.R) | A bigger look for every evolved form of the seven new creatures (Lv 10 and Lv 25): a bigger ball and a bigger giveaway, like a longer horn, taller ears, a slatted crate and then a vault. Needs evolutions.R, new_creatures.R and creature_sprites.R. |
| [`horse.R`](horse.R) | HORSE challenges: Swish Sam and Range Rita (once beaten), Gym Leader Splash (once you have the Shooting Badge) and the roaming Wanderin' Wren ask for HORSE. Call a trick shot (bank shot, no-look, behind the backboard, corner three, reverse layup); make it and they must match it or take a letter. Same odds and rules for the CPU. Win for a free rare item, one per trainer per day. |
| [`live_weather.R`](live_weather.R) | Live weather: the real sky where the player is. The game asks once for the player's location (or a city or ZIP code) and keeps the choice in the save; Change on the weather bar asks again. OpenWeather first (key in the `OPENWEATHER_API_KEY` environment variable, set in a `.Renviron` next to app.R that never goes to GitHub), Open-Meteo if there's no key or it fails, dry if both fail. Real rain closes the outdoor courts; real snow turns the outdoor maps white, closes the courts and sends everyone to the indoor gyms. Checked every 30 minutes. |
| [`win_probability.R`](win_probability.R) | The live win chance bar across the top of every battle (1v1 and 2v2, Game Boy and classic looks). After each possession it plays out a few "what if" trips with the real rules, both sides picking like the game's CPU, and works out the rest of the game from how each side scores. It only uses what's on the screen, never peeks at the CPU's next move, never changes a roll and never writes anything; the AI never reads it. |
| [`multiplayer.R`](multiplayer.R) | Online 1v1 (first version). Play online in the Coach Center: Host a game makes a 6-character room code, Join takes a friend's code, the lobby shows both players' active creatures, then a live battle where the player with the ball picks a shot and the other picks a defense, neither seeing the other's pick. Once both are in, the possession plays out with the same `resolve_possession()` rules as single player, on a neutral court. First to 11. Both games read the room every 1.5 seconds and check in every 5; a player whose game stops checking in for 60 seconds loses, and Leave game gives it up right away. No XP, coins or practice from online games, and the save is never touched. The shared state is one Supabase table (`multiplayer_tables.sql`); the address and key live in `supabase_config.json`, which never goes to GitHub. `options(cl_mp_local = TRUE)` runs it with a pretend server inside R, for two tabs on one laptop. Tests: `multiplayer_test.R`. |
| [`shot_charts.R`](shot_charts.R) | Shot charts on the Player Stats screen: a half-court heat map for every creature on your squad, showing where its shots come from (at the rim, paint, mid-range, three, deep, picked by the move that took the shot) and how often they fall (blue cold, gray in between, red hot), with made/tries and each spot's share of its shots. Counts your creatures' shots in single-player 1v1 and 2v2 games; online games, the win bar's "what if" runs and the CPU's shots don't count. Kept on each creature in the save, so the chart follows it to the bench and through evolutions. Never touches the dice. |
| [`league.R`](league.R) | The 10-week season, standings and top-four playoffs. |
| [`on_fire.R`](on_fire.R) | On Fire: three threes in a row gets the ball again. |
| [`type_matchups.R`](type_matchups.R) | The six-type wheel and the 6% shot edge. |

### Creatures and progression

| File | What it does |
|---|---|
| [`character_creation.R`](character_creation.R) | Build a custom creature: name, playstyle, position, home court, celebration and starting stats. |
| [`coach_drills.R`](coach_drills.R) | Coach Lab practice. Finished games earn drill sessions to spend on skills. |
| [`defense_specialists.R`](defense_specialists.R) | Unlockable defense specialties like Super Blocks and Super Steals. |
| [`loadouts.R`](loadouts.R) | Learn new moves and pick the four you bring into a game. |
| [`weight_room.R`](weight_room.R) | Strength training, bulking and slimming. Strength and weight affect finishes and rebounds. |
| [`evolutions.R`](evolutions.R) | Optional evolutions at levels 10 and 25. |
| [`daily_rare_item.R`](daily_rare_item.R) | The gear shop's quick-buy Gatorade and daily rare item. |
| [`hall_of_fame.R`](hall_of_fame.R) | Career stats per creature and retired-jersey banners. |

### Tools (run on a laptop, not part of the game)

| Folder | What it does |
|---|---|
| [`balance_simulator/`](balance_simulator/) | The balance simulator. `Rscript balance_simulator/balance_sim.R` loads the real game rules and plays tens of thousands of games: every creature against every other at Lv 5, 15 and 30, every move against every defense, and one-move tests against the smart CPU. It flags anything too strong and writes a report, tables and charts to `balance_simulator/results/`. It only reports and never changes a number in the game. Kept out of the shinyapps.io upload by `.rscignore`. |

[`screenshots/`](screenshots/) holds the gameplay captures. Older shots of [Blacktop City](blacktop-city.png), [Riverside](riverside.png) and [Riverside Gym](riverside-gym.png) are still in the repo.

## Online multiplayer setup (one time)

1. Make a free project at [supabase.com](https://supabase.com) (New project, any name, any region near you).
2. In the project, open **SQL Editor**, click **New query**, paste all of [`multiplayer_tables.sql`](multiplayer_tables.sql) and click **Run**. It makes the `cl_rooms` table and lets the game read, add and update rooms, nothing else.
3. Click **Connect** at the top of the project, or open **Project Settings** and then **API Keys**. Copy the **Project URL** (it looks like `https://abcd1234.supabase.co`) and the **publishable** key (older projects call it the **anon public** key). Never use the secret or service_role key here.
4. In the game's folder, copy `supabase_config.example.json` to `supabase_config.json` and paste the two values in place of `YOUR-PROJECT` and `YOUR-ANON-KEY`.
5. Run `source("multiplayer_test.R")` in RStudio. Part 2 plays one game against your real Supabase project.
6. Deploy as usual. `supabase_config.json` goes up to shinyapps.io with the game (it has to, so the live game can reach Supabase) but never to GitHub (`.gitignore`). Only the R server reads it, so the key never reaches a player's browser.

## Under the hood

- The world maps are character grids in R; each letter is a tile drawn as SVG.
- Every shot is a probability built from the two creatures' stats, then rolled with `runif()`.
- Game state lives in Shiny `reactiveValues`; saves use `saveRDS()` plus cloud sync.
- New features plug in by wrapping core functions, so each module can be added or removed on its own.
- Balance is checked by simulating games in R (`balance_simulator/`). For example, the XP curve was flattened in v1.17 after the numbers showed Lv 25 took about 490 wins. It now takes about 175.

## Roadmap

**Current build: v1.17 (Dec. 18, 2026).** On Fire, type matchups, the daily rare item, the Hall of Fame, a darker night map and balance fixes. **Next up: new creatures.**

### Completed

- **Core game:** five areas, two gyms, a gear shop and Coach Centers.
- **Basketball and progression:** 1v1 and 2v2, a squad of up to six, defense, rebounds, signature moves, coins and gear.
- **Build your own creature:** creation, Coach Lab, weight room, defense specialties, move loadouts and evolutions.
- **Rivals:** the Rival File tracks how you play, and opponents read your habits.
- **Living world, stages 1 and 2:** clock-driven day and night, gym hours, weather and roaming trainers.
- **Season and playoffs** at the Riverside League Office.
- **v1.17:** On Fire, type matchups, daily rare items, Hall of Fame, darker night map, faster leveling and a Lucky headband fix.
- **Presentation and saves:** Player Stats screen, Game Boy look, touch controls, save slots, autosave and cloud sync.

### Next up

- New creatures: **Swatodile** (crocodile center), **Roodunk** (kangaroo dunker), **Slidewing** (penguin defender) and **Twisterhoop** (wind creature).
- Dawn and dusk encounters and glowing streetlights.

### 2027 plan

Target windows are rough and may move.

| Target | Planned work |
|---|---|
| **February** | Automated tests and deploys from GitHub. |
| **February–March** | Move cloud saves to Supabase and add player accounts. |
| **March** | A balance simulator that flags overpowered moves and matchups. |
| **April** | Ghost battles: friends play against a squad that copies your habits. |
| **April–May** | Live, turn-based online battles. |
| **May** | A ranked ladder. |
| **June–July** | Live win probability and shot charts per creature. |
| **July–August** | A public league stats page and possession-by-possession replays. |
| **Fall** | Real local weather, more indoor courts, new routes and animated sprites. |
| **Winter** | Offline play with webR, one polished app for every device, and game-only trash talk from rivals and gym leaders. |

### Ideas for later

- **More ways to play:** wild 2v2 crews, draft nights, three-point and dunk contests, and 2v2 combo plays.
- **More depth:** court types, and-ones, rival grudges, rotating gear and a legendary creature quest.
- **More reasons to come back:** trophies, a Scout Book and a shareable highlight mixtape.
- **Sharing:** an itch.io release, updates on r/rstats and LinkedIn, and award entries.

## Credits

Designed and directed by Qumonie Knox. Built with help from AI coding assistants (Claude), which is also credited in the game.
