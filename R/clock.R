# How much time comes off the clock after a conversion. The clock usually keeps running,
# so this ranges from a few seconds to the full play clock, depending on the time left
# and the score. Other results stop the clock and use one average time each
# (see R/01_prepare_data.R).

# Win probability is computed at these times and interpolated in between
time_points <- seq(5, 50, by = 5)

clock_situation <- function(qtr, half_secs, margin) {
  state <- ifelse(margin > 0, "leading", ifelse(margin < 0, "trailing", "tied"))
  dplyr::case_when(
    qtr == 2 & half_secs <= 120 ~ "1st half, last 2:00",
    qtr <= 3                    ~ "Quarters 1-3",
    half_secs <= 120            ~ paste("4th quarter, last 2:00,", state),
    half_secs <= 300            ~ paste("4th quarter, 5:00-2:00,", state),
    .default                    = paste("4th quarter, before 5:00,", state))
}
# In the last 2 minutes of a half, use every observed time. Elsewhere, use the average.
uses_spread <- function(situation) grepl("last 2:00", situation)

# Conversions to learn times from: fourth downs, plus third downs in situations with
# fewer than 200 fourths, since the clock works the same way on both downs.
# In the last 2 minutes, only plays with at least 50 seconds left are used, so the end
# of the half does not cut the observed time short.
min_clock_plays <- 200
pick_clock_plays <- function(clock) {
  clock <- clock[!uses_spread(clock$situation) | clock$half_secs >= max(time_points), ]
  fourths <- table(factor(clock$situation[clock$down == 4], unique(clock$situation)))
  clock[clock$down == 4 | fourths[clock$situation] < min_clock_plays, ]
}

# Splits each time between the two nearest time points (times x points)
split_time <- function(secs) {
  secs <- pmin(pmax(secs, min(time_points)), max(time_points))
  pmax(1 - abs(outer(secs, time_points, "-")) / 5, 0)
}

# Share of weight on each time point (points x refits) in one situation.
# w: weight of each game in each refit (games x refits).
time_shares <- function(situation, clock_plays, games, w) {
  s <- clock_plays[clock_plays$situation == situation, ]
  w <- w[match(s$game_id, games), , drop = FALSE]
  if (uses_spread(situation)) return(sweep(t(split_time(s$elapsed)) %*% w, 2, colSums(w), "/"))
  t(split_time(colSums(w * s$elapsed) / colSums(w)))
}
