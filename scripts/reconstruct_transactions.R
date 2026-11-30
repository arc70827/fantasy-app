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
                                     player_path = file.path("data", "fantasy_player_data.csv"),
                                     manager_path = file.path("data", "fantasy_manager_data.csv")) {
  # Teams are identified by manager (ESPN ID), not by team name, because
  # managers rename their teams during a season. Each manager row gives the
  # team name used between a start and an end week.
  managers <- read_csv(manager_path, show_col_types = FALSE) |>
    transmute(
      espn_id = `ESPN ID`,
      team_name = `Team Name`,
      start = as.integer(`Start Year`) * 100L + as.integer(`Start Week`),
      end = as.integer(`End Year`) * 100L + as.integer(`End Week`)
    ) |>
    filter(!is.na(espn_id), nzchar(espn_id))

  players <- read_csv(player_path, show_col_types = FALSE) |>
    filter(Year == season) |>
    transmute(
      season_week = as.integer(Year) * 100L + as.integer(Week),
      week = as.integer(Week),
      team_name = `Fantasy Team`,
      player = `Player Name`
    ) |>
    distinct() |>
    inner_join(managers, by = "team_name", relationship = "many-to-many") |>
    filter(season_week >= start, season_week <= end) |>
    transmute(week, team = espn_id, player) |>
    distinct()

  # Playoff weeks list only the teams still alive. The league has no
  # trades in the playoffs, so for those weeks we compare only teams that
  # have rosters in both weeks, and record any team change as a drop plus
  # a pickup, never as a trade.
  teams_per_week <- players |> group_by(week) |> summarise(teams = n_distinct(team), .groups = "drop")
  full_team_count <- max(teams_per_week$teams)
  weeks <- sort(unique(players$week))
  full_weeks <- teams_per_week |> filter(teams == full_team_count) |> pull(week)

  events <- list()

  for (i in seq_along(weeks)[-1]) {
    prev_all <- players |> filter(week == weeks[i - 1])
    cur_all <- players |> filter(week == weeks[i])

    playoff_week <- !(weeks[i] %in% full_weeks)

    shared_teams <- intersect(unique(prev_all$team), unique(cur_all$team))
    prev <- prev_all |> filter(team %in% shared_teams)
    cur <- cur_all |> filter(team %in% shared_teams)

    prev_rostered <- unique(prev$player)
    cur_rostered <- unique(cur$player)

    left <- anti_join(prev, cur, by = c("team", "player"))
    joined <- anti_join(cur, prev, by = c("team", "player"))

    if (playoff_week) {
      # No trades in the playoffs: a team change is a drop plus a pickup.
      events[[i]] <- bind_rows(
        left |> transmute(week = weeks[i], move = "drop",
                          player, from_team = team, to_team = NA_character_),
        joined |> transmute(week = weeks[i], move = "add_or_waiver",
                            player, from_team = NA_character_, to_team = team)
      )
      next
    }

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
