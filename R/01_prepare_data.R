# Builds the fourth-down data set used by the bootstrap.
# Ported from fourth_down_econ_project/final_project.qmd, same rules and assumptions.
# Run from the project root: Rscript R/01_prepare_data.R
# Output: data/prepared.rds

suppressPackageStartupMessages({ library(nflreadr); library(dplyr)
                              library(parallel) })
source("R/load_pbp.R")
source("R/clock.R")
source("R/kickoffs.R")

# ---- Load -------------------------------------------------------------------
pbp <- load_pbp_cached(2015:2025, cols = c(
  "game_id", "play_id", "season", "week", "game_half", "qtr", "down", "ydstogo",
  "yardline_100", "half_seconds_remaining", "game_seconds_remaining", "home_team",
  "away_team", "posteam", "defteam", "home_coach", "away_coach", "score_differential",
  "posteam_timeouts_remaining", "defteam_timeouts_remaining", "spread_line", "desc",
  "play_type", "epa", "wp", "yards_gained", "touchdown", "td_team", "safety",
  "interception", "fumble_lost", "third_down_converted", "fourth_down_converted",
  "passer_player_id", "rusher_player_id", "kick_distance", "return_yards", "touchback",
  "field_goal_result", "kickoff_attempt", "extra_point_attempt", "two_point_attempt",
  "extra_point_result", "two_point_conv_result", "defensive_two_point_conv",
  "defensive_extra_point_conv"))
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
  mutate(next_team = lead(posteam), next_yl = lead(yardline_100),
         elapsed = half_seconds_remaining - lead(half_seconds_remaining)) |> ungroup()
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

# ---- Tries after touchdowns -----------------------------------------------------
# margin: the scoring team's lead after the touchdown and before the try
tries <- pbp |>
  filter(season >= 2016, qtr <= 4, extra_point_attempt %in% 1 | two_point_attempt %in% 1) |>
  transmute(game_id, qtr, secs = game_seconds_remaining, margin = score_differential,
            two = two_point_attempt %in% 1,
            points = case_when(
              defensive_two_point_conv %in% 1 | defensive_extra_point_conv %in% 1 ~ -2,
              two & two_point_conv_result %in% "success" ~ 2,
              !two & extra_point_result %in% "good" ~ 1, .default = 0))

# ---- Kickoffs ------------------------------------------------------------------
# posteam is the receiving team. Free kicks after a safety are left out, and so are
# kickoffs that ended the half.
kickoffs <- pbp |>
  filter(season >= 2016, qtr <= 4, !is.na(posteam),
         (play_type == "kickoff" & kickoff_attempt == 1) | (!is.na(down) & !is.na(yardline_100))) |>
  group_by(game_id, game_half) |>
  mutate(next_team = lead(posteam), spot = lead(yardline_100), after_safety = lag(safety) %in% 1) |>
  ungroup() |> filter(play_type == "kickoff", !after_safety) |>
  mutate(onside = grepl("onside", desc, ignore.case = TRUE),
         situation = onside_situation(-score_differential, qtr, half_seconds_remaining),
         result = case_when(touchdown %in% 1 & td_team == posteam ~ "return_td",
                            touchdown %in% 1 ~ "kick_td",
                            next_team == posteam ~ "receive", next_team != posteam ~ "keep")) |>
  filter(!is.na(result)) |>
  select(game_id, season, situation, onside, result, spot)
# Average start after a regular kickoff, by rule period
start_yl <- with(filter(kickoffs, !onside, result == "receive"),
                 tapply(spot, kick_period(season), mean))
cat("Average kickoff start, yards from own goal:\n"); print(round(100 - start_yl, 1))

# ---- Time until the next scrimmage play ------------------------------------------
# After a conversion that keeps the drive going (R/clock.R)
clock_results <- go_results |>
  filter(if_else(down == 4, fourth_down_converted, third_down_converted) == 1,
         !(touchdown == 1 & td_team %in% posteam), !is.na(elapsed)) |>
  transmute(game_id, down, half_secs = half_seconds_remaining, elapsed,
            situation = clock_situation(qtr, half_seconds_remaining, score_differential))
# After everything else: one average each. Scores include the kickoff that follows.
fourth_times <- with_next |> filter(down == 4, qtr <= 4, !is.na(elapsed)) |>
  mutate(scored = touchdown == 1 & td_team == posteam, allowed = touchdown == 1 & !scored,
         result = case_when(
           play_type == "field_goal" & field_goal_result == "made" ~ "fg_make",
           play_type == "field_goal" ~ "fg_miss",
           !play_type %in% c("pass", "run", "punt") ~ NA,
           safety == 1 ~ "safety", scored ~ "td", allowed ~ "def_td",
           play_type == "punt" & next_team == posteam ~ "punt_keep",
           play_type == "punt" ~ "punt",
           fourth_down_converted == 0 ~ "fail")) |>
  filter(!is.na(result))
avg_time <- tapply(fourth_times$elapsed, fourth_times$result, mean)
cat("Average seconds until the next play:\n"); print(round(avg_time, 1))

# ---- Win probability after each outcome ------------------------------------------
# None of these depend on the conversion or field goal models, so they are computed
# once here and reused in every bootstrap refit.
# elapsed: seconds until the next play. If that ends the game, the result is a win, a
# loss, or a coin flip when tied (overtime is not modeled). If it ends the first half,
# the second half starts at the average kickoff spot for that season (start_yl).
next_wp <- function(df, offense_keeps, yl, points = 0, elapsed = 0) {
  if (elapsed > 0) {
    margin <- df$score_differential + points
    over <- df$half_seconds_remaining <= elapsed
    late <- over & df$qtr > 2; half <- over & df$qtr <= 2
    df$half_seconds_remaining <- df$half_seconds_remaining - elapsed
    df$game_seconds_remaining <- df$game_seconds_remaining - elapsed
    wp <- numeric(nrow(df)); yl <- rep_len(yl, nrow(df))
    wp[late] <- (sign(margin[late]) + 1) / 2
    if (any(!over)) wp[!over] <- next_wp(df[!over, ], offense_keeps, yl[!over], points)
    for (gets_ball in c(TRUE, FALSE)) {
      i <- half & df$receive_2h_ko == gets_ball
      if (any(i)) wp[i] <- next_wp(
        mutate(df[i, ], qtr = 3, receive_2h_ko = 0, half_seconds_remaining = 1800,
               game_seconds_remaining = 1800, posteam_timeouts_remaining = 3,
               defteam_timeouts_remaining = 3), gets_ball, df$start_yl[i], points)
    }
    return(wp)
  }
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

fourth_wp <- fourth |> filter(qtr <= 4) |>
  mutate(start_yl = unname(start_yl[kick_period(season)]))
td <- fourth_wp$ydstogo >= fourth_wp$yardline_100
fourth_wp$wp_convert <- ifelse(td, next_wp(fourth_wp, FALSE, 75, points = 7),
  next_wp(fourth_wp, TRUE, fourth_wp$yardline_100 - fourth_wp$ydstogo))
fourth_wp$wp_fail    <- next_wp(fourth_wp, FALSE, 100 - fourth_wp$yardline_100)
fourth_wp$wp_fg_make <- next_wp(fourth_wp, FALSE, 75, points = 3)
fourth_wp$wp_fg_miss <- next_wp(fourth_wp, FALSE,
  100 - pmax(fourth_wp$yardline_100 + fg_offset - 10, 20))
wp_punt_raw <- next_wp(fourth_wp, FALSE, predict(punt_model, fourth_wp))
# Scores with no time off the clock, for comparison
no_clock <- list(td = next_wp(fourth_wp, FALSE, 75, points = 7),
                 def_td = next_wp(fourth_wp, TRUE, 75, points = -7),
                 safety = next_wp(fourth_wp, FALSE, 65, points = -2))
# The same outcomes with time off the clock
after <- function(offense_keeps, yl, points, result)
  next_wp(fourth_wp, offense_keeps, yl, points, elapsed = avg_time[[result]])
# Scores followed by a kickoff to the 25, for comparison
at_25 <- list(td = after(FALSE, 75, 7, "td"), def_td = after(TRUE, 75, -7, "def_td"),
              fg_make = after(FALSE, 75, 3, "fg_make"))
# Scores followed by each kickoff result, in the order of kick_states() (R/kickoffs.R).
# After a return touchdown or a kicking-team touchdown, the next kickoff is average.
after_score <- function(points, result, offense_kicks) {
  other <- if (offense_kicks) -7 else 7    # return touchdown, from the offense's side
  cols <- c(lapply(kick_spots, \(yl) c(!offense_kicks, yl, points)),
            lapply(kick_spots, \(yl) c(offense_kicks, yl, points)),
            list(c(offense_kicks, NA, points + other), c(!offense_kicks, NA, points - other)))
  g <- mclapply(cols, \(k) after(k[1] == 1, if (is.na(k[2])) fourth_wp$start_yl else k[2],
                                 k[3], result), mc.cores = n_cores)
  g <- do.call(cbind, g)
  stopifnot(is.numeric(g), dim(g) == c(nrow(fourth_wp), length(cols)), !anyNA(g))
  g
}
n_cores <- max(1, min(6, detectCores() - 2, na.rm = TRUE))
kick_grid <- list(fg_make = after_score(3, "fg_make", TRUE))
for (p in 6:8) {   # touchdown plus a try worth 0, 1, or 2 (R/touchdowns.R)
  kick_grid[[paste0("td", p)]]     <- after_score(p, "td", TRUE)
  kick_grid[[paste0("def_td", p)]] <- after_score(-p, "def_td", FALSE)
}
# The defense returning the try for 2 is rare, so the next drive starts at the average spot
returned_try <- list(td = after(FALSE, fourth_wp$start_yl, 4, "td"),
                     def_td = after(TRUE, fourth_wp$start_yl, -4, "def_td"))
# Safety: the opponent gets 2 points and the ball after a free kick, near its own 40
wp_safety <- after(FALSE, 60, -2, "safety")
fourth_wp$wp_fg_miss_clock <- after(FALSE,
  100 - pmax(fourth_wp$yardline_100 + fg_offset - 10, 20), 0, "fg_miss")

# Win probability with a 1st down at every yard line, for either team (plays x 99 yards).
# 02_bootstrap.R averages over these using the real results above. Each grid covers only
# the plays that need it: at[i] is the grid row for play i, or 0 if it is not covered.
wp_grid <- function(offense_keeps, elapsed = 0, needed = rep(TRUE, nrow(fourth_wp))) {
  df <- fourth_wp[needed, ]
  g <- mclapply(1:99, \(yl) next_wp(df, offense_keeps, rep(yl, nrow(df)), elapsed = elapsed),
                mc.cores = n_cores)
  g <- do.call(cbind, g)
  stopifnot(is.numeric(g), dim(g) == c(nrow(df), 99), !anyNA(g))
  at <- integer(nrow(fourth_wp)); at[needed] <- seq_len(nrow(df))
  list(at = at, wp = g)
}
can_punt  <- fourth_wp$yardline_100 >= 30
grids <- list(fail = wp_grid(FALSE, avg_time[["fail"]]),
              punt = wp_grid(FALSE, avg_time[["punt"]], can_punt),
              punt_keep = wp_grid(TRUE, avg_time[["punt_keep"]], can_punt),
              # No time off the clock, for comparison
              opp_no_clock = wp_grid(FALSE), keep_no_clock = wp_grid(TRUE))

# Conversions need several times. Where the average is used, only the time points around
# it are computed, wide enough (4 standard errors) to cover every bootstrap refit.
clock_plays <- pick_clock_plays(clock_results)
fourth_wp$situation <- with(fourth_wp,
  clock_situation(qtr, half_seconds_remaining, score_differential))
stopifnot(fourth_wp$situation %in% clock_plays$situation)
time_range <- clock_plays |> group_by(situation) |>
  summarise(m = mean(elapsed), se = sd(elapsed) / sqrt(n())) |>
  mutate(low  = if_else(uses_spread(situation), min(time_points), 5 * floor((m - 4 * se) / 5)),
         high = if_else(uses_spread(situation), max(time_points), 5 * ceiling((m + 4 * se) / 5)))
r <- match(fourth_wp$situation, time_range$situation)
grids$convert <- lapply(time_points, \(t) wp_grid(TRUE, t,
  !td & t >= time_range$low[r] & t <= time_range$high[r]))

fourth_wp <- fourth_wp |> mutate(
  wp_punt = if_else(yardline_100 >= 30, wp_punt_raw, NA_real_),
  fg_dist = if_else(yardline_100 + fg_offset <= 65, yardline_100 + fg_offset, NA_real_),
  actual  = if_else(decision == "go", "go", "kick")) |>
  select(game_id, play_id, season, week, posteam, defteam, posteam_coach, desc, qtr,
         game_seconds_remaining, score_differential, ydstogo, yardline_100,
         off_str, def_str, trailing_late, decision, actual, wp,
         wp_convert, wp_fail, wp_fg_make, wp_fg_miss, wp_punt, fg_dist,
         wp_fg_miss_clock, situation, half_seconds_remaining)

dir.create("data", showWarnings = FALSE)
saveRDS(list(fourth_wp = fourth_wp, go_plays = go_plays, third_plays = third_plays,
             fg_attempts = fg_attempts, conv_results = conv_results,
             fail_results = fail_results, punt_results = punt_results,
             wp_safety = wp_safety, grids = grids, clock_plays = clock_plays,
             clock_results = clock_results,
             kickoffs = kickoffs, kick_grid = kick_grid,
             tries = tries, returned_try = returned_try, at_25 = at_25, no_clock = no_clock, all_games = unique(fourth$game_id)),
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
