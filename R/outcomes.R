# Averages win probability over realistic results of going for it and of punting,
# instead of assuming a conversion gains exactly the yards needed, a failure leaves the
# ball in place, and every punt lands at the average spot.
#
# For each fourth down, find about 200 real plays with similar yards to go and the
# closest field position, apply their results to this spot, and average.

n_similar <- 200         # going for it
n_similar_punt <- 500    # punts are plentiful, so these stay within a few yards
min_punt_yl <- 30        # no punts from closer than this
conv_group <- function(ytg) cut(ytg, c(0, 1, 2, 3, 5, 7, 10, Inf), labels = FALSE)
fail_group <- function(ytg) cut(ytg, c(0, 1, 3, 7, Inf), labels = FALSE)   # fewer plays

# Which conversions to learn from. "main": fourth downs only through 7 yards to go. From
# 8 yards on, fourth-down conversions are too scarce to match on field position, so third
# downs are added. "third" is the check for selection bias.
pick_conversions <- function(conv, use = c("main", "fourth", "third")) {
  use <- match.arg(use)
  switch(use, main   = conv[conv$down == 4 | conv$ydstogo >= 8, ],
              fourth = conv[conv$down == 4, ],
              third  = conv[conv$down == 3, ])
}

nearest <- function(pool, yl, n = n_similar) {
  dist <- abs(pool$yardline_100 - yl)
  pool[dist <= sort(dist)[min(n, length(dist))], ]   # keeps ties
}

# Share of outcomes ending in each state. For going for it there are 100: states 1-99 are
# yards from the end zone for whichever team has the ball, and 100 is a touchdown (for the
# defense, on a failure). Punts have more; see punt_shares.
# w: weight of each game in each refit (games x refits).
state_shares <- function(state, game, w, n_states = 100) {
  w <- w[game, , drop = FALSE]
  out <- matrix(0, n_states, ncol(w))
  sums <- rowsum(w, state)
  out[as.integer(rownames(sums)), ] <- sums
  sweep(out, 2, colSums(w), "/")
}
conversion_shares <- function(ytg, yl, conv, games, w) {
  if (ytg >= yl) return(rbind(matrix(0, 99, ncol(w)), 1))   # goal to go: touchdown
  s <- nearest(conv[conv_group(conv$ydstogo) == conv_group(ytg), ], yl)
  spot <- yl - ytg - s$extra
  state_shares(ifelse(s$td | spot <= 0, 100, spot), match(s$game_id, games), w)
}
failure_shares <- function(ytg, yl, fail, games, w) {
  s <- nearest(fail[fail_group(fail$ydstogo) == fail_group(ytg), ], yl)
  # Without a turnover, a failed play cannot gain the yards needed
  shift <- ifelse(s$turnover, s$shift, pmin(s$shift, ytg - 1))
  spot <- pmin(pmax(round(100 - yl + shift), 1), 99)
  state_shares(ifelse(s$def_td, 100, spot), match(s$game_id, games), w)
}

# Win probability at every yard line for plays i. Stops if the grid does not cover them.
grid_rows <- function(grid, i) {
  stopifnot(grid$at[i] > 0)
  grid$wp[grid$at[i], , drop = FALSE]
}

# Average win probability after converting and after failing, for plays i that share
# the same yards to go and yard line. Returns plays x refits matrices.
# times: time_shares() for each clock situation, or NULL to take no time off the clock.
# kicks: kickoff_shares(), or NULL to start every drive after a score at the 25. Its
# tries element is try_shares(); without it, every touchdown is worth 7.
after_score_wp <- function(i, score, d, kicks, n_refits) {
  if (is.null(kicks)) matrix(d$at_25[[score]][i], length(i), n_refits)
  else if (is.null(kicks$tries)) after_kickoff(i, paste0(score, 7), d, kicks)
  else after_touchdown(i, score, d, kicks)
}
realistic_wp <- function(i, d, conv, w, times, kicks) {
  ytg <- d$fourth_wp$ydstogo[i[1]]; yl <- d$fourth_wp$yardline_100[i[1]]
  spots <- conversion_shares(ytg, yl, conv, d$all_games, w)
  fails <- failure_shares(ytg, yl, d$fail_results, d$all_games, w)
  if (is.null(times)) return(list(
    convert = cbind(grid_rows(d$grids$keep_no_clock, i), d$no_clock$td[i]) %*% spots,
    fail = cbind(grid_rows(d$grids$opp_no_clock, i), d$no_clock$def_td[i]) %*% fails))

  by_refit <- function(wp, share) sweep(wp, 2, share, "*")
  convert <- by_refit(after_score_wp(i, "td", d, kicks, ncol(w)), spots[100, ])
  if (ytg < yl) for (s in unique(d$fourth_wp$situation[i])) {
    here <- which(d$fourth_wp$situation[i] == s)
    for (k in which(rowSums(times[[s]]) > 0)) {
      wp <- grid_rows(d$grids$convert[[k]], i[here]) %*% spots[1:99, , drop = FALSE]
      convert[here, ] <- convert[here, ] + by_refit(wp, times[[s]][k, ])
    }
  }
  list(convert = convert,
       fail = grid_rows(d$grids$fail, i) %*% fails[1:99, , drop = FALSE] +
         by_refit(after_score_wp(i, "def_td", d, kicks, ncol(w)), fails[100, ]))
}

# Punts: 1-99 opponent has the ball, 100-198 kicking team keeps it (yard line + 99),
# then kicking-team touchdown, touchdown against, and safety.
# Matched on field position only, so every team gets a league-average punter and returner.
punt_shares <- function(yl, punts, games, w) {
  s <- nearest(punts, yl, n_similar_punt)
  state <- ifelse(s$result == "opp", s$spot,
           ifelse(s$result == "keep", s$spot + 99,
                  match(s$result, c("td", "def_td", "safety")) + 198))
  state_shares(state, match(s$game_id, games), w, n_states = 201)
}

# Average win probability after punting, for plays i that share a yard line.
# Returns a plays x refits matrix, all NA where punting is not allowed.
realistic_punt <- function(i, d, w, kicks, clock = TRUE) {
  yl <- d$fourth_wp$yardline_100[i[1]]
  if (yl < min_punt_yl) return(matrix(NA_real_, length(i), ncol(w)))
  shares <- punt_shares(yl, d$punt_results, d$all_games, w)
  if (!clock) return(
    cbind(grid_rows(d$grids$opp_no_clock, i), grid_rows(d$grids$keep_no_clock, i),
          d$no_clock$td[i], d$no_clock$def_td[i], d$no_clock$safety[i]) %*% shares)
  cbind(grid_rows(d$grids$punt, i), grid_rows(d$grids$punt_keep, i), d$wp_safety[i]) %*%
    shares[c(1:198, 201), , drop = FALSE] +
    sweep(after_score_wp(i, "td", d, kicks, ncol(w)), 2, shares[199, ], "*") +
    sweep(after_score_wp(i, "def_td", d, kicks, ncol(w)), 2, shares[200, ], "*")
}
