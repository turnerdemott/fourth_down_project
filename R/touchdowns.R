# What a touchdown is really worth: 6 points plus the try. How often teams go for 2
# comes from what they really do at that score and time. Success rates are league averages.

# Situations for the try, from the scoring team's margin after the touchdown and before
# the try. Quarters 1-3 share one rate. In the 4th quarter each margin is split at 5:00 if
# both it and the time have at least min_tries; otherwise the whole quarter is used for
# that margin, and margins that are still too rare are combined.
min_tries <- 30
try_cells <- function(tries) {
  q4 <- tries[tries$qtr == 4, ]
  often <- function(x) names(which(table(x) >= min_tries))
  list(split = often(paste(q4$margin, q4$secs <= 300)), whole = often(q4$margin))
}
try_group <- function(margin, qtr, secs, cells) {
  split <- paste(margin, secs <= 300); whole <- as.character(margin)
  dplyr::case_when(qtr <= 3 ~ "quarters 1-3",
                   split %in% cells$split ~ split,
                   whole %in% cells$whole ~ whole,
                   margin < 0 ~ "behind, rare margin",
                   .default = "ahead, rare margin")
}

# Chance the try adds 0, 1, or 2 points, or that the defense returns it for 2, in each
# situation (4 x refits). w: weight of each game in each refit (games x refits).
try_shares <- function(tries, games, w) {
  cells <- try_cells(tries)
  wt <- w[match(tries$game_id, games), , drop = FALSE]
  rate <- function(hit, among) colSums(wt[among, , drop = FALSE] * hit[among]) /
    colSums(wt[among, , drop = FALSE])
  kick_good <- rate(tries$points == 1, !tries$two)
  two_good  <- rate(tries$points == 2, tries$two)
  returned  <- rate(tries$points == -2, rep(TRUE, nrow(tries)))
  group <- try_group(tries$margin, tries$qtr, tries$secs, cells)
  q4 <- tries$qtr == 4
  # Whole-quarter groups use every 4th-quarter try at that margin
  members <- function(g) if (g %in% cells$whole) q4 & as.character(tries$margin) == g else group == g
  groups <- union(unique(group), c(cells$whole, "behind, rare margin", "ahead, rare margin"))
  shares <- sapply(groups, function(g) {
    two <- rate(tries$two, members(g))
    one <- (1 - two) * kick_good; both <- two * two_good
    rbind("0" = 1 - one - both - returned, "1" = one, "2" = both, returned = returned)
  }, simplify = FALSE)
  list(cells = cells, shares = shares)
}

# Win probability for plays i after a touchdown, the try, and the kickoff that follows
# (plays x refits). score: "td" for the offense, "def_td" against it.
after_touchdown <- function(i, score, d, kicks) {
  f <- d$fourth_wp[i, ]
  margin <- if (score == "td") f$score_differential + 6 else 6 - f$score_differential
  group <- try_group(margin, f$qtr, f$game_seconds_remaining, kicks$tries$cells)
  share <- function(result) do.call(rbind, lapply(kicks$tries$shares[group], \(s) s[result, ]))
  out <- share("returned") * d$returned_try[[score]][i]
  for (extra in 0:2) out <- out + share(as.character(extra)) *
    after_kickoff(i, paste0(score, 6 + extra), d, kicks)
  out
}
