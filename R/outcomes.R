# Averages win probability over realistic results of going for it, instead of assuming
# a conversion gains exactly the yards needed and a failure leaves the ball in place.
#
# For each fourth down, find about 200 real plays with similar yards to go and the
# closest field position, apply their results to this spot, and average.

n_similar <- 200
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

nearest <- function(pool, yl) {
  dist <- abs(pool$yardline_100 - yl)
  pool[dist <= sort(dist)[min(n_similar, length(dist))], ]   # keeps ties
}

# Share of outcomes ending in each of 100 states. States 1-99 are yards from the end
# zone for whichever team has the ball; 100 is a touchdown (for the defense, on a failure).
# w: weight of each game in each refit (games x refits).
state_shares <- function(state, game, w) {
  w <- w[game, , drop = FALSE]
  out <- matrix(0, 100, ncol(w))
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

# Average win probability after converting and after failing, for plays i that share
# the same yards to go and yard line. Returns plays x refits matrices.
realistic_wp <- function(i, d, conv, w) {
  ytg <- d$fourth_wp$ydstogo[i[1]]; yl <- d$fourth_wp$yardline_100[i[1]]
  list(convert = cbind(d$wp_keep[i, , drop = FALSE], d$wp_td[i]) %*%
         conversion_shares(ytg, yl, conv, d$all_games, w),
       fail = cbind(d$wp_opp[i, , drop = FALSE], d$wp_def_td[i]) %*%
         failure_shares(ytg, yl, d$fail_results, d$all_games, w))
}
