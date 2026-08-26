#### BAIS 462 Assignment 7: Ethical Web Scraping ####
#### Tommy Aug ####
#### Topic: NBA three-point growth by player type ####

# Research question:
# What player types are responsible for the NBA's increase in three-point
# attempts, and has the increase in volume been matched by better shooting
# efficiency?

library(tidyverse)
library(rvest)
library(httr)

# Identifying user agent.
set_config(user_agent("Tommy Aug; BAIS 462 Assignment 7 educational scraping project"))

# Seasons to scrape.
# Example: 2015 = 2014-15 NBA season page.
# Example: 2025 = 2024-25 NBA season page.
seasons <- 2015:2025

urls <- paste0(
  "https://www.basketball-reference.com/leagues/NBA_",
  seasons,
  "_per_game.html"
)

# Function: scrape one season of NBA per-game stats.
scrape_one_season <- function(page_url, season_year) {

  message("Scraping season: ", season_year)

  page_html <- read_html(page_url)

  stats_table <- 
    page_html %>%
    html_element("table#per_game_stats") %>%
    html_table(fill = TRUE)

  # Basketball-Reference repeats the header row inside long tables.
  stats_table <- 
    stats_table %>%
    filter(Player != "Player")

  # Handle either Tm or Team column naming.
  if ("Team" %in% names(stats_table) & !"Tm" %in% names(stats_table)) {
    stats_table <- 
      stats_table %>%
      rename(Tm = Team)
  }

  clean_table <- 
    stats_table %>%
    transmute(
      season = season_year,
      player = Player,
      pos = Pos,
      age = parse_number(as.character(Age)),
      team = Tm,
      games = parse_number(as.character(G)),
      minutes = parse_number(as.character(MP)),
      fga = parse_number(as.character(FGA)),
      three_pa = parse_number(as.character(`3PA`)),
      three_pct = parse_number(as.character(`3P%`)),
      pts = parse_number(as.character(PTS)),
      source_url = page_url
    ) %>%
    mutate(
      primary_pos = str_extract(pos, "^[A-Z]+")
    )

  return(clean_table)
}

# Loop over season URLs.
nba_stats_raw <- tibble()

for (i in seq_along(urls)) {

  temp_stats <- scrape_one_season(
    page_url = urls[i],
    season_year = seasons[i]
  )

  nba_stats_raw <- 
    bind_rows(nba_stats_raw, temp_stats)

  # Ethical scraping rate: 2-3+ seconds between requests.
  if (i < length(urls)) {
    Sys.sleep(3)
  }
}

# Remove duplicate player-season rows caused by traded players.
# Basketball-Reference uses combined-team rows such as "2TM" or "3TM"
# for traded players. Keep the combined row and remove individual team rows.
players_with_multi_team <- 
  nba_stats_raw %>%
  filter(str_detect(team, "^[0-9]+TM$") | team == "TOT") %>%
  distinct(player, season)

nba_stats_clean <- 
  nba_stats_raw %>%
  anti_join(players_with_multi_team, by = c("player", "season")) %>%
  bind_rows(
    nba_stats_raw %>%
      semi_join(players_with_multi_team, by = c("player", "season")) %>%
      filter(str_detect(team, "^[0-9]+TM$") | team == "TOT")
  ) %>%
  arrange(season, player) %>%
  filter(!is.na(player), !is.na(games))

# Create output folder if needed.
if (!dir.exists("data")) {
  dir.create("data")
}

# Save static dataset.
write_csv(nba_stats_clean, "data/nba_three_point_stats_2015_2025.csv")

# Quick checks.
glimpse(nba_stats_clean)
nrow(nba_stats_clean)
ncol(nba_stats_clean)

nba_stats_clean %>%
  count(season)

nba_stats_clean %>%
  summarise(
    rows = n(),
    players = n_distinct(player),
    seasons = n_distinct(season),
    columns = ncol(nba_stats_clean)
  )
