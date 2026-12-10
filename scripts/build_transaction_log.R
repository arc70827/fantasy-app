# ============================================================
# BUILD TRANSACTION LOG
#
# One row per player movement (add, drop, waiver claim, trade)
# for every season from 2022 on.
#
# Seasons with an exact ESPN transaction feed use that feed:
#   probe_output/espn_communication_<season>.json, if it has moves.
# Every other season is reconstructed from weekly rosters
# (scripts/reconstruct_transactions.R). Reconstructed seasons show
# weekly net changes only: moves made and undone within one week are
# missing, preseason moves are missing, and trades are inferred.
#
# Output: data/fantasy_transactions.csv
#   season, date, week, type, player_name, from_manager, to_manager, source
#
# Run from the project folder:
#   Rscript scripts/build_transaction_log.R
# ============================================================

suppressPackageStartupMessages({
  library(httr2)
  library(jsonlite)
  library(dplyr)
  library(readr)
  library(tibble)
})

source("scripts/parse_trades.R")
source("scripts/reconstruct_transactions.R")

manager_path_default <- file.path("data", "fantasy_manager_data.csv")

# ESPN ID (with braces) -> manager name.
read_manager_lookup <- function(manager_path = manager_path_default) {
  read_csv(manager_path, show_col_types = FALSE) |>
    transmute(espn_id = `ESPN ID`, manager = Manager) |>
    filter(!is.na(espn_id), nzchar(espn_id)) |>
    distinct(espn_id, .keep_all = TRUE)
}

# ESPN's public player list. No login is needed.
fetch_player_names <- function(season) {
  filter_header <- toJSON(
    list(players = list(limit = 20000)),
    auto_unbox = TRUE
  )

  resp <- request(
    sprintf(
      "https://lm-api-reads.fantasy.espn.com/apis/v3/games/ffl/seasons/%d/players",
      season
    )
  ) |>
    req_url_query(scoringPeriodId = 0, view = "players_wl") |>
    req_headers(`x-fantasy-filter` = as.character(filter_header)) |>
    req_perform()

  players <- resp_body_json(resp, simplifyVector = TRUE)
  tibble(player_id = as.integer(players$id), player_name = players$fullName)
}

# Exact rows from one season's raw ESPN feed. Returns NULL if the feed
# has no transaction messages for that season.
exact_transactions <- function(json_path, season, managers) {
  moves <- parse_espn_moves(json_path, season)

  if (nrow(moves) == 0) {
    return(NULL)
  }

  # Team number -> owner, from each owner's own add and drop messages.
  # Waiver messages (180/181) are authored by ESPN's nightly task, not
  # the owner, so they can't be used here.
  owner_by_team <- moves |>
    filter(move %in% c("add", "drop")) |>
    mutate(team = if_else(move == "add", gaining_team, losing_team)) |>
    filter(!is.na(team), team != 0L) |>
    distinct(team, author)

  conflicts <- owner_by_team |>
    count(team) |>
    filter(n > 1)

  if (nrow(conflicts) > 0) {
    stop(
      "Some team numbers map to more than one owner: ",
      paste(conflicts$team, collapse = ", "),
      call. = FALSE
    )
  }

  team_manager <- owner_by_team |>
    left_join(managers, by = c("author" = "espn_id")) |>
    select(team, manager)

  manager_of <- function(team) {
    name <- team_manager$manager[match(team, team_manager$team)]

    case_when(
      is.na(team) ~ NA_character_,
      team == 0L ~ "Waivers",
      !is.na(name) ~ name,
      TRUE ~ paste("Team", team)
    )
  }

  names_table <- fetch_player_names(season)

  moves |>
    left_join(names_table, by = "player_id") |>
    transmute(
      season = season,
      date = format(timestamp, "%Y-%m-%d", tz = "America/New_York"),
      week = NA_integer_,
      type = recode(
        move,
        add = "Add",
        waiver_add = "Waiver add",
        drop = "Drop",
        waiver_drop = "Drop",
        trade_move = "Trade",
        trade_drop = "Dropped after trade"
      ),
      player_name = coalesce(player_name, paste("Player", player_id)),
      from_manager = case_when(
        move == "add" ~ "Free agent",
        move == "waiver_add" ~ "Waivers",
        TRUE ~ manager_of(losing_team)
      ),
      to_manager = case_when(
        move %in% c("drop", "waiver_drop", "trade_drop") ~ "Free agent",
        TRUE ~ manager_of(gaining_team)
      ),
      source = "ESPN feed"
    )
}

# Inferred rows for a season with no usable feed. Uses weekly net
# changes from the reconstruction, so each row is a hypothesis.
reconstructed_transactions <- function(season, managers) {
  manager_of <- function(team) {
    managers$manager[match(team, managers$espn_id)]
  }

  reconstruct_transactions(season) |>
    transmute(
      season = season,
      date = NA_character_,
      week = as.integer(week),
      type = recode(
        move,
        add_or_waiver = "Add",
        drop = "Drop",
        likely_trade = "Trade"
      ),
      player_name = player,
      from_manager = case_when(
        move == "add_or_waiver" ~ "Free agent",
        TRUE ~ manager_of(from_team)
      ),
      to_manager = case_when(
        move == "drop" ~ "Free agent",
        TRUE ~ manager_of(to_team)
      ),
      source = "Weekly rosters"
    )
}

# seasons: integer vector. exact_json: named list, season (as text) ->
# path to that season's raw ESPN feed. Seasons without a usable feed
# are reconstructed.
build_transaction_log <- function(seasons,
                                  exact_json = list(),
                                  manager_path = manager_path_default) {
  managers <- read_manager_lookup(manager_path)

  pieces <- lapply(seasons, function(season) {
    json_path <- exact_json[[as.character(season)]]
    exact <- NULL

    if (!is.null(json_path) && file.exists(json_path)) {
      exact <- exact_transactions(json_path, season, managers)
    }

    if (!is.null(exact)) {
      exact
    } else {
      reconstructed_transactions(season, managers)
    }
  })

  bind_rows(pieces) |>
    arrange(season, date, week, type, player_name)
}

if (sys.nframe() == 0L) {
  seasons <- 2022:2026
  exact_json <- setNames(
    as.list(file.path("probe_output", sprintf("espn_communication_%d.json", seasons))),
    as.character(seasons)
  )
  out_path <- Sys.getenv("TXN_OUT", unset = file.path("data", "fantasy_transactions.csv"))

  log <- build_transaction_log(seasons, exact_json)
  write_csv(log, out_path)

  summary_table <- log |>
    count(season, source, name = "rows")
  print(as.data.frame(summary_table), row.names = FALSE)
  message("Wrote ", nrow(log), " transaction rows to ", out_path)
}
