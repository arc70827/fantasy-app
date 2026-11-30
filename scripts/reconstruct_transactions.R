# ============================================================
# RECONSTRUCT A TRANSACTION LOG FROM WEEKLY ROSTERS
#
# For seasons where ESPN's transaction feed isn't available, this
# infers moves by comparing each week's roster with the week before.
#
# Event labels (weekly granularity, so every event is a hypothesis):
#   add_or_waiver   player joined a roster and was on no roster the week before
#   drop            player left a roster and is on no roster this week
#   likely_trade    player left one team and joined another in the same week;
#                   this can't be told apart from a drop plus a pickup
#
# Week 1 has no earlier snapshot, so it is used only as a baseline.
#
# Usage:
#   source("scripts/reconstruct_transactions.R")
#   events <- reconstruct_transactions(2025)
# ============================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

reconstruct_transactions <- function(season,
                                     player_path = file.path("data", "fantasy_player_data.csv")) {
  players <- read_csv(player_path, show_col_types = FALSE) |>
    filter(Year == season) |>
    transmute(week = as.integer(Week), team = `Fantasy Team`, player = `Player Name`) |>
    distinct()

  # Playoff weeks only list the teams still alive, so comparing them with
  # the regular season would read every eliminated roster as dropped.
  # Keep only weeks where every team has a roster.
  teams_per_week <- players |> group_by(week) |> summarise(teams = n_distinct(team), .groups = "drop")
  full_team_count <- max(teams_per_week$teams)
  weeks <- teams_per_week |> filter(teams == full_team_count) |> pull(week) |> sort()

  players <- players |> filter(week %in% weeks)

  events <- list()

  for (i in seq_along(weeks)[-1]) {
    prev <- players |> filter(week == weeks[i - 1])
    cur <- players |> filter(week == weeks[i])

    prev_rostered <- unique(prev$player)
    cur_rostered <- unique(cur$player)

    left <- anti_join(prev, cur, by = c("team", "player"))
    joined <- anti_join(cur, prev, by = c("team", "player"))

    # Players who switched teams this week.
    switched <- inner_join(
      left |> rename(from_team = team),
      joined |> rename(to_team = team),
      by = "player"
    )

    # Left a team and are on no roster this week: a plain drop.
    dropped <- left |>
      filter(!player %in% cur_rostered) |>
      transmute(week = weeks[i], move = "drop",
                player, from_team = team, to_team = NA_character_)

    # Joined a team and were on no roster last week: a free agent or waiver add.
    added <- joined |>
      filter(!player %in% prev_rostered) |>
      transmute(week = weeks[i], move = "add_or_waiver",
                player, from_team = NA_character_, to_team = team)

    # Switched teams: labeled as a likely trade.
    traded <- switched |>
      transmute(week = weeks[i], move = "likely_trade",
                player, from_team, to_team)

    events[[i]] <- bind_rows(dropped, added, traded)
  }

  bind_rows(events) |>
    arrange(week, move, player)
}

# Compares reconstructed events with the real 2026 trade feed by player name.
# Only names are compared, not timing, so this measures agreement, not exactness.
score_against_feed <- function(events, feed_csv = file.path("data", "fantasy_trade_data.csv")) {
  feed <- read_csv(feed_csv, show_col_types = FALSE)

  real_traded <- unique(feed$player_name[feed$move == "traded"])
  real_moved_any <- unique(c(feed$player_name))

  inferred_trades <- events |> filter(move == "likely_trade")

  precision <- mean(inferred_trades$player %in% real_traded)
  recall <- mean(real_traded %in% inferred_trades$player)

  tibble(
    inferred_trade_events = nrow(inferred_trades),
    share_of_inferred_trades_that_were_real = round(precision, 3),
    real_traded_players = length(real_traded),
    share_of_real_traded_players_found = round(recall, 3)
  )
}
