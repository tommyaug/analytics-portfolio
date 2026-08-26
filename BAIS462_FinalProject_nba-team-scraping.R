#### BAIS 462 Final Project: Secondary Data Scraping Script ####
#### Tommy Aug ####
#### Secondary data: NBA team per-game stats from Basketball-Reference ####

# Purpose:
# This script collects team-level NBA per-game statistics from Basketball-Reference
# for the 2015 through 2025 seasons. It is used as the secondary data source
# for the final project so player-level three-point trends can be compared
# to team-level three-point trends.

library(tidyverse)
library(rvest)
library(httr)

set_config(user_agent("Tommy Aug; BAIS 462 Final Project educational scraping project"))

seasons <- 2015:2025

team_urls <- paste0(
  "https://www.basketball-reference.com/leagues/NBA_",
  seasons,
  ".html"
)

scrape_one_team_season <- function(page_url, season_year) {

  message("Scraping team season: ", season_year)

  page_html <- read_html(page_url)

  team_table <- 
    page_html %>%
    html_element("table#per_game-team") %>%
    html_table(fill = TRUE)

  team_clean <- 
    team_table %>%
    filter(Team != "Team") %>%
    transmute(
      season = season_year,
      team = str_remove(Team, "\\*$"),
      games = parse_number(as.character(G)),
      team_fg = parse_number(as.character(FG)),
      team_fga = parse_number(as.character(FGA)),
      team_fg_pct = parse_number(as.character(`FG%`)),
      team_three_p = parse_number(as.character(`3P`)),
      team_three_pa = parse_number(as.character(`3PA`)),
      team_three_pct = parse_number(as.character(`3P%`)),
      team_pts = parse_number(as.character(PTS)),
      source_url = page_url
    ) %>%
    filter(
      !str_detect(team, "League Average"),
      !is.na(team), 
      !is.na(team_three_pa)
    )

  return(team_clean)
}

nba_team_stats <- tibble()

for (i in seq_along(team_urls)) {

  temp_team_stats <- scrape_one_team_season(
    page_url = team_urls[i],
    season_year = seasons[i]
  )

  nba_team_stats <- 
    bind_rows(nba_team_stats, temp_team_stats)

  if (i < length(team_urls)) {
    Sys.sleep(3)
  }
}

if (!dir.exists("data")) {
  dir.create("data")
}

write_csv(nba_team_stats, "data/nba_team_three_point_stats_2015_2025.csv")

glimpse(nba_team_stats)
nrow(nba_team_stats)
ncol(nba_team_stats)

nba_team_stats %>%
  count(season)

nba_team_stats %>%
  summarise(
    rows = n(),
    teams = n_distinct(team),
    seasons = n_distinct(season),
    columns = ncol(nba_team_stats)
  )
