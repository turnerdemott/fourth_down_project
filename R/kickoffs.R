# Where drives start after a kickoff, using real kickoffs from the same rules.
# Regular kickoffs are grouped by touchback spot (the 25, then 30, then 35). Onside kicks
# are grouped separately: they got harder in 2018, when the kicking team lost its
# running start. A season after the last period uses the last period.

kick_period   <- function(season) findInterval(season, c(2016, 2024, 2025))
onside_period <- function(season) findInterval(season, c(2016, 2018))

# When the kicking team might try an onside kick: behind in the last 5 minutes.
# Returns 1-6 by points behind and time left, or 0 for a regular kickoff.
onside_situation <- function(kicker_margin, qtr, half_secs) {
  behind <- findInterval(-kicker_margin, c(1, 9, 17))
  ifelse(qtr == 4 & half_secs <= 300 & behind > 0, behind + 3 * (half_secs <= 120), 0)
}

# Results: the receiving team has the ball, the kicking team has the ball, a return
# touchdown, or a touchdown for the kicking team. Starting spots are split between the
# nearest two of these yard lines (yards from the end zone for whoever has the ball).
kick_spots <- seq(5, 95, by = 5)
kick_states <- function(result, spot) {
  n <- length(kick_spots)
  near <- pmax(1 - abs(outer(pmin(pmax(spot, 5), 95), kick_spots, "-")) / 5, 0)
  near[is.na(near)] <- 0
  cbind(near * (result == "receive"), near * (result == "keep"),
        result == "return_td", result == "kick_td")
}

# Share of kickoffs ending in each state (states x refits) for every rule period, and how
# often teams try an onside kick in each situation.
# w: weight of each game in each refit (games x refits).
kickoff_shares <- function(kickoffs, games, w) {
  share <- function(k) {
    wk <- w[match(k$game_id, games), , drop = FALSE]
    sweep(crossprod(kick_states(k$result, k$spot), wk), 2, colSums(wk), "/")
  }
  late <- kickoffs[kickoffs$situation > 0, ]
  onside <- late[late$onside, ]
  regular <- kickoffs[!kickoffs$onside, ]   # surprise onside kicks are left out
  rate <- t(sapply(1:6, function(s) {
    k <- late[late$situation == s, ]; wk <- w[match(k$game_id, games), , drop = FALSE]
    colSums(wk * k$onside) / colSums(wk)
  }))
  list(regular = lapply(split(regular, kick_period(regular$season)), share),
       onside  = lapply(split(onside, onside_period(onside$season)), share),
       rate    = matrix(rate, nrow = 6))
}

# Win probability for plays i after a score and the kickoff that follows
# (plays x refits). score: "fg_make", or a touchdown and its points, such as "td7" for
# the offense and "def_td7" against it.
after_kickoff <- function(i, score, d, shares) {
  f <- d$fourth_wp[i, ]
  points <- if (score == "fg_make") 3 else as.numeric(sub("\\D+", "", score))
  kicker_margin <- if (startsWith(score, "def")) points - f$score_differential
                   else f$score_differential + points
  situation <- onside_situation(kicker_margin, f$qtr, f$half_seconds_remaining)
  out <- matrix(0, length(i), ncol(shares$rate))
  for (rows in split(seq_along(i), paste(f$season, situation))) {
    season <- f$season[rows[1]]; s <- situation[rows[1]]
    mix <- shares$regular[[kick_period(season)]]
    if (s > 0) {
      onside <- shares$onside[[onside_period(season)]]
      mix <- sweep(mix, 2, 1 - shares$rate[s, ], "*") + sweep(onside, 2, shares$rate[s, ], "*")
    }
    out[rows, ] <- d$kick_grid[[score]][i[rows], , drop = FALSE] %*% mix
  }
  out
}
