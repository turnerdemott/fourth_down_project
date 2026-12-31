# Builds the fourth-down data set used by the bootstrap.
# Ported from fourth_down_econ_project/final_project.qmd, same rules and assumptions.
# Run from the project root: Rscript R/01_prepare_data.R
# Output: data/prepared.rds

suppressPackageStartupMessages({ library(nflreadr); library(dplyr)
                              library(parallel) })
source("R/load_pbp.R")

# ---- Load -------------------------------------------------------------------
pbp <- load_pbp_cached(2015:2025)
fix_team <- function(x) {
  case_when(x == "OAK" ~ "LV", x == "SD" ~ "LAC", x == "STL" ~ "LA", .default = x)
}
kick_ids <- load_rosters(2016:2025) |>
  filter(position %in% c("P", "K"), !is.na(gsis_id)) |> distinct(gsis_id) |> pull(gsis_id)

# ---- Team strength: EPA per play from earlier games only ----------------------
plays <- pbp |> filter(play_type %in% c("pass", "run"), !is.na(epa)) |>
  mutate(posteam = fix_team(posteam), defteam = fix_team(defteam))
prior_epa <- function(data, team_col) {
  weekly <- data |> group_by(season, week, team = {{ team_col }}) |>
    summarise(epa_sum = sum(epa), n = n(), .groups = "drop")
  last_season <- weekly |> group_by(season, team) |>
    summarise(last_season = sum(epa_sum) / sum(n), .groups = "drop") |>
    mutate(season = season + 1)
  weekly |> group_by(season, team) |> arrange(week, .by_group = TRUE) |>
    mutate(prior_weeks = lag(cumsum(epa_sum)) / lag(cumsum(n))) |> ungroup() |>
    left_join(last_season, by = c("season", "team")) |>
    mutate(epa_prior = coalesce(prior_weeks, last_season)) |>
    select(season, week, team, epa_prior)
}
off_strength <- prior_epa(plays, posteam) |> rename(posteam = team, off_epa_prior = epa_prior)
def_strength <- prior_epa(plays, defteam) |> rename(defteam = team, def_epa_prior = epa_prior)

add_features <- function(df) {
  df |> mutate(
    trailing_late = as.integer(score_differential < 0 & game_seconds_remaining <= 300),
    off_str = off_epa_prior * 10, def_str = def_epa_prior * 10)  # 1 unit = 0.1 EPA per play
}

# ---- Fourth downs -------------------------------------------------------------
opening_receiver <- pbp |> filter(season >= 2016, qtr == 1, play_type == "kickoff") |>
  group_by(game_id) |> slice(1) |> ungroup() |>
  transmute(game_id, opening_receiver = fix_team(posteam))

fourth <- pbp |>
  filter(season >= 2016, down == 4, !is.na(play_type),
         !play_type %in% c("no_play", "qb_kneel", "qb_spike"),
         !(game_seconds_remaining <= 120 & abs(score_differential) > 24)) |>
  mutate(
    across(c(posteam, defteam, home_team, away_team), fix_team),
    posteam_coach = if_else(posteam == home_team, home_coach, away_coach),
    decision = case_when(play_type %in% c("pass", "run") ~ "go", play_type == "punt" ~ "punt",
                         play_type == "field_goal" ~ "fg"),
    fake_kick = decision == "go" &
      (passer_player_id %in% kick_ids | rusher_player_id %in% kick_ids)) |>
  filter(!is.na(decision)) |>
  left_join(off_strength, by = c("season", "week", "posteam")) |>
  left_join(def_strength, by = c("season", "week", "defteam")) |>
  left_join(opening_receiver, by = "game_id") |>
  mutate(receive_2h_ko = as.integer(qtr <= 2 & posteam != opening_receiver)) |>
  add_features()

# ---- Data the conversion and kicking models are fit on -------------------------
go_plays <- fourth |> filter(decision == "go", !fake_kick) |>
  mutate(converted = fourth_down_converted) |>
  select(game_id, converted, ydstogo, yardline_100, off_str, def_str, trailing_late)
third_plays <- pbp |>
  filter(season >= 2016, down == 3, play_type %in% c("pass", "run"), ydstogo <= 10) |>
  mutate(across(c(posteam, defteam), fix_team)) |>
  left_join(off_strength, by = c("season", "week", "posteam")) |>
  left_join(def_strength, by = c("season", "week", "defteam")) |>
  add_features() |> mutate(converted = third_down_converted) |>
  select(game_id, converted, ydstogo, yardline_100, off_str, def_str, trailing_late)
fg_attempts <- fourth |>
  filter(decision == "fg", !is.na(field_goal_result), !is.na(kick_distance)) |>
  mutate(made = as.integer(field_goal_result == "made")) |>
  select(game_id, made, kick_distance, yardline_100)
fg_offset <- median(fg_attempts$kick_distance - fg_attempts$yardline_100)

punts <- fourth |> filter(decision == "punt", !is.na(kick_distance)) |>
  mutate(opp_yl = if_else(touchback == 1, 80,
                          100 - yardline_100 + kick_distance - coalesce(return_yards, 0)),
         opp_yl = pmin(pmax(opp_yl, 1), 99))
punt_model <- lm(opp_yl ~ poly(yardline_100, 3), data = punts)

# ---- Where the ball ends up after going for it ------------------------------------
# Real plays that show how far conversions go and where failures leave the opponent.
# next_* is the next scrimmage play in the same half.
with_next <- pbp |>
  filter(season >= 2016, !is.na(posteam), !is.na(yardline_100), !is.na(down)) |>
  group_by(game_id, game_half) |>
  mutate(next_team = lead(posteam), next_yl = lead(yardline_100)) |> ungroup()
go_results <- with_next |>
  filter(down %in% 3:4, qtr <= 4, play_type %in% c("pass", "run"),
         !(passer_player_id %in% kick_ids | rusher_player_id %in% kick_ids))
# Conversions: yards gained past the sticks. Goal-to-go is left out because converting
# there is always a touchdown.
conv_results <- go_results |>
  filter(if_else(down == 4, fourth_down_converted, third_down_converted) == 1,
         ydstogo < yardline_100) |>
  transmute(game_id, down, ydstogo, yardline_100,
            extra = pmax(yards_gained - ydstogo, 0),
            td = touchdown == 1 & td_team %in% posteam)
# Failures: how far the opponent's starting spot is from the original line of scrimmage
# (positive = worse for the opponent). Fourth downs only: on third down, teams accept
# short gains and avoid interceptions because they can still kick.
fail_results <- go_results |> filter(down == 4, fourth_down_converted == 0) |>
  mutate(turnover = interception == 1 | fumble_lost == 1,
         def_td = touchdown == 1 & td_team %in% defteam,
         spot = if_else(next_team == defteam, next_yl, NA_real_),
         shift = coalesce(spot - (100 - yardline_100), if_else(turnover, NA_real_, yards_gained)),
         shift = if_else(def_td, 0, shift)) |>
  filter(!is.na(shift)) |>
  select(game_id, ydstogo, yardline_100, turnover, def_td, shift)

# ---- Where the ball ends up after a punt -----------------------------------------
# Every result counts, good and bad: muffs the kicking team recovers, blocks, return
# touchdowns, and safeties. spot is yards from the end zone for whoever has the ball.
# If the half ended on the punt, the spot comes from the kick and return distance.
punt_results <- with_next |>
  filter(down == 4, qtr <= 4, play_type == "punt") |>
  mutate(kick_spot = if_else(touchback == 1, 80,
                             100 - yardline_100 + kick_distance - coalesce(return_yards, 0)),
         result = case_when(touchdown == 1 & td_team == posteam ~ "td",
                            touchdown == 1 ~ "def_td",
                            safety == 1 ~ "safety",
                            next_team == posteam ~ "keep",
                            .default = "opp"),
         spot = pmin(pmax(coalesce(next_yl, kick_spot), 1), 99)) |>
  filter(!is.na(spot)) |>
  select(game_id, yardline_100, result, spot)

# ---- Win probability after each outcome ------------------------------------------
# None of these depend on the conversion or field goal models, so they are computed
# once here and reused in every bootstrap refit.
next_wp <- function(df, offense_keeps, yl, points = 0) {
  yl <- pmin(pmax(round(yl), 1), 99)
  state <- data.frame(
    home_team = df$home_team, posteam = if (offense_keeps) df$posteam else df$defteam,
    receive_2h_ko = if (offense_keeps) df$receive_2h_ko
                    else as.integer(df$qtr <= 2) * (1 - df$receive_2h_ko),
    score_differential = if (offense_keeps) df$score_differential + points
                         else -(df$score_differential + points),
    half_seconds_remaining = df$half_seconds_remaining,
    game_seconds_remaining = df$game_seconds_remaining, spread_line = df$spread_line,
    down = 1, ydstogo = pmin(10, yl), yardline_100 = yl,
    posteam_timeouts_remaining = if (offense_keeps) df$posteam_timeouts_remaining
                                 else df$defteam_timeouts_remaining,
    defteam_timeouts_remaining = if (offense_keeps) df$defteam_timeouts_remaining
                                 else df$posteam_timeouts_remaining)
  wp <- nflfastR::calculate_win_probability(state)$vegas_wp
  if (offense_keeps) wp else 1 - wp
}

fourth_wp <- fourth |> filter(qtr <= 4)
td <- fourth_wp$ydstogo >= fourth_wp$yardline_100
fourth_wp$wp_convert <- ifelse(td, next_wp(fourth_wp, FALSE, 75, points = 7),
  next_wp(fourth_wp, TRUE, fourth_wp$yardline_100 - fourth_wp$ydstogo))
fourth_wp$wp_fail    <- next_wp(fourth_wp, FALSE, 100 - fourth_wp$yardline_100)
fourth_wp$wp_fg_make <- next_wp(fourth_wp, FALSE, 75, points = 3)
fourth_wp$wp_fg_miss <- next_wp(fourth_wp, FALSE,
  100 - pmax(fourth_wp$yardline_100 + fg_offset - 10, 20))
wp_punt_raw <- next_wp(fourth_wp, FALSE, predict(punt_model, fourth_wp))
# Win probability with the ball at every yard line, for either team (plays x 99 yards).
# 02_bootstrap.R averages over these using the real results above.
n_cores <- max(1, min(4, detectCores() - 2, na.rm = TRUE))
wp_at <- function(offense_keeps) {
  g <- mclapply(1:99, \(yl) next_wp(fourth_wp, offense_keeps, rep(yl, nrow(fourth_wp))),
                mc.cores = n_cores)
  g <- do.call(cbind, g)
  stopifnot(is.numeric(g), dim(g) == c(nrow(fourth_wp), 99), !anyNA(g))
  g
}
wp_keep <- wp_at(TRUE)    # offense has 1st down, this far from the end zone
wp_opp  <- wp_at(FALSE)   # opponent has 1st down, this far from the end zone
wp_td     <- next_wp(fourth_wp, FALSE, 75, points = 7)
wp_def_td <- next_wp(fourth_wp, TRUE, 75, points = -7)
# Safety: the opponent gets 2 points and the ball after a free kick, near its own 35
wp_safety <- next_wp(fourth_wp, FALSE, 65, points = -2)

fourth_wp <- fourth_wp |> mutate(
  wp_punt = if_else(yardline_100 >= 30, wp_punt_raw, NA_real_),
  fg_dist = if_else(yardline_100 + fg_offset <= 65, yardline_100 + fg_offset, NA_real_),
  actual  = if_else(decision == "go", "go", "kick")) |>
  select(game_id, play_id, season, week, posteam, defteam, posteam_coach, desc, qtr,
         game_seconds_remaining, score_differential, ydstogo, yardline_100,
         off_str, def_str, trailing_late, decision, actual, wp,
         wp_convert, wp_fail, wp_fg_make, wp_fg_miss, wp_punt, fg_dist)

dir.create("data", showWarnings = FALSE)
saveRDS(list(fourth_wp = fourth_wp, go_plays = go_plays, third_plays = third_plays,
             fg_attempts = fg_attempts, conv_results = conv_results,
             fail_results = fail_results, punt_results = punt_results,
             wp_safety = wp_safety, wp_keep = wp_keep, wp_opp = wp_opp,
             wp_td = wp_td, wp_def_td = wp_def_td, all_games = unique(fourth$game_id)),
        "data/prepared.rds", compress = FALSE)

# ---- Check: refit the paper's model (80% training games) and compare -------------
set.seed(2026)
games <- unique(fourth$game_id)
train <- sample(games, size = round(0.8 * length(games)))
m  <- glm(converted ~ ydstogo + yardline_100 + off_str + def_str + trailing_late,
          data = filter(go_plays, game_id %in% train), family = binomial)
fg <- glm(made ~ kick_distance, data = fg_attempts, family = binomial)
chk <- fourth_wp |> mutate(
  p = predict(m, fourth_wp, type = "response"),
  p_fg = predict(fg, data.frame(kick_distance = fg_dist), type = "response"),
  gap = p * wp_convert + (1 - p) * wp_fail -
    pmax(p_fg * wp_fg_make + (1 - p_fg) * wp_fg_miss, wp_punt, na.rm = TRUE))
cat("Reproduction check (paper's value in parentheses)\n")
cat("  Plays:                ", nrow(chk), "(37278)\n")
cat("  Missing gaps:         ", sum(is.na(chk$gap)), "\n")
cat("  Kicked, model said go:", sum(chk$gap > 0 & chk$actual == "kick"), "(10535)\n")
cat("  Went, model said kick:", sum(chk$gap <= 0 & chk$actual == "go"), "(1529)\n")
cat("  Wins lost by kicking: ", round(sum(chk$gap[chk$gap > 0 & chk$actual == "kick"]), 1), "(~144)\n")
