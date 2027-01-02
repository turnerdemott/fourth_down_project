# Puts a range on every fourth-down recommendation by bootstrapping whole games.
# Each refit re-estimates the conversion model, the field goal model, and where the
# ball ends up after going for it or punting, and how long the clock runs after a
# conversion, where drives start after kickoffs, and the points from the try after a
# touchdown.
#
# Three versions run on the same draws:
#   main     spline for yards to go, realistic results (R/outcomes.R), clock (R/clock.R),
#            real kickoffs (R/kickoffs.R), real tries after touchdowns (R/touchdowns.R)
#   _exact   same conversion model, but a conversion gains exactly the yards needed,
#            a failure leaves the ball in place, punts land at the average spot, no
#            time comes off the clock, drives after a score start at the 25, and
#            every touchdown is worth 7
#   _linear  the original paper: straight line for yards to go, same assumptions as _exact
#
# Run from the project root, after 01_prepare_data.R: Rscript R/02_bootstrap.R
# Output: output/recommendations.csv  one row per fourth down
#         output/bootstrap_models.rds  refit coefficients, reusable on new plays

suppressPackageStartupMessages({ library(dplyr); library(ranger); library(parallel)
                              library(splines) })
source("R/clock.R")
source("R/kickoffs.R")
source("R/touchdowns.R")
source("R/outcomes.R")

# ---- Settings -----------------------------------------------------------------
n_boot    <- 1000   # number of refits
confident <- 0.95   # share of refits that must agree to call a play confident
seed      <- 2026
n_cores   <- max(1, min(6, detectCores() - 2, na.rm = TRUE))

d <- readRDS("data/prepared.rds")
plays <- d$fourth_wp
# Curve bends at 2 and 5 yards and is straight (on the log-odds scale) past 10, where
# attempts are thin. R/03_compare_shapes.R compares this with other shapes.
conv_formula <- converted ~ ns(ydstogo, knots = c(2, 5), Boundary.knots = c(1, 10)) +
  yardline_100 + off_str + def_str + trailing_late
linear_formula <- converted ~ ydstogo + yardline_100 + off_str + def_str + trailing_late

# ---- Point estimates: fit on all attempts ----------------------------------------
conv_fit <- glm(conv_formula, data = d$go_plays, family = binomial)
lin_fit  <- glm(linear_formula, data = d$go_plays, family = binomial)
fg_fit   <- glm(made ~ kick_distance, data = d$fg_attempts, family = binomial)

# ---- Refit on resampled games -----------------------------------------------------
# Drawing games with replacement is the same as weighting each play by how many
# times its game was drawn (0, 1, 2, ...), which avoids copying data.
# Everything uses the same draws. They are made up front so results do not depend
# on the number of cores.
set.seed(seed)
n_games <- length(d$all_games)
draws <- replicate(n_boot, tabulate(sample.int(n_games, replace = TRUE), n_games))
conv_game <- match(d$go_plays$game_id, d$all_games)
fg_game   <- match(d$fg_attempts$game_id, d$all_games)
stopifnot(!anyNA(conv_game), !anyNA(fg_game),
          d$conv_results$game_id %in% d$all_games, d$fail_results$game_id %in% d$all_games,
          d$punt_results$game_id %in% d$all_games)

refit_all <- function(fit, game) {
  X <- model.matrix(fit); y <- fit$y
  stopifnot(nrow(X) == length(game))
  out <- do.call(rbind, mclapply(seq_len(n_boot), function(b) {
    m <- glm.fit(X, y, weights = draws[game, b], family = binomial())
    c(m$coefficients, ok = m$converged)
  }, mc.cores = n_cores))
  stopifnot(nrow(out) == n_boot, all(out[, "ok"] == 1), !anyNA(out))
  out[, colnames(out) != "ok"]
}
conv_boot <- refit_all(conv_fit, conv_game)
lin_boot  <- refit_all(lin_fit, conv_game)
fg_boot   <- refit_all(fg_fit, fg_game)

# ---- Score every play ----------------------------------------------------------------
# Matrices below are plays x (1 + n_boot): column 1 is the point estimate, the rest are
# refits. Plays are handled in groups with the same yards to go and yard line.
X_all <- model.matrix(delete.response(terms(conv_fit)), plays)
X_lin <- model.matrix(delete.response(terms(lin_fit)), plays)
X_fg  <- cbind(1, plays$fg_dist)
stopifnot(nrow(X_all) == nrow(plays), nrow(X_lin) == nrow(plays))
weights <- cbind(1, draws)
spots <- split(seq_len(nrow(plays)), paste(plays$ydstogo, plays$yardline_100))
main_conv <- pick_conversions(d$conv_results, "main")
situations <- sort(unique(plays$situation))
times_for <- function(w) sapply(situations, time_shares, d$clock_plays, d$all_games, w,
                                simplify = FALSE)
times <- times_for(weights)
stopifnot(!sapply(times, anyNA))
kicks <- kickoff_shares(d$kickoffs, d$all_games, weights)
kicks$tries <- try_shares(d$tries, d$all_games, weights)
stopifnot(!sapply(unlist(list(kicks$regular, kicks$onside, kicks$tries$shares,
                               list(kicks$rate)), FALSE), anyNA))

# Win probability after punting, a made field goal, and a miss. Each can be one value
# per play or a matrix shaped like p_fg.
best_kick <- function(p_fg, punt, make, miss) {
  fg   <- p_fg * make + (1 - p_fg) * miss
  full <- fg; full[] <- punt; punt <- full
  pmax(fg, punt, na.rm = TRUE)
}
go_value <- function(p, convert, fail) p * convert + (1 - p) * fail
prob <- function(X, i, est, boot) plogis(X[i, , drop = FALSE] %*% t(rbind(est, boot)))

score_spot <- function(i) {
  p_fg  <- prob(X_fg, i, coef(fg_fit), fg_boot)
  punt  <- realistic_punt(i, d, weights, kicks)
  make  <- after_kickoff(i, "fg_make", d, kicks)
  kick  <- best_kick(p_fg, punt, make, plays$wp_fg_miss_clock[i])
  kick_avg_spot <- best_kick(p_fg, plays$wp_punt[i], plays$wp_fg_make[i], plays$wp_fg_miss[i])
  p     <- prob(X_all, i, coef(conv_fit), conv_boot)
  p_lin <- prob(X_lin, i, coef(lin_fit), lin_boot)
  wp    <- realistic_wp(i, d, main_conv, weights, times, kicks)
  gaps  <- list(main   = go_value(p, wp$convert, wp$fail) - kick,   # all realistic
                exact  = go_value(p, plays$wp_convert[i], plays$wp_fail[i]) - kick_avg_spot,
                linear = go_value(p_lin, plays$wp_convert[i], plays$wp_fail[i]) - kick_avg_spot)
  q <- function(m) t(apply(m[, -1, drop = FALSE], 1, quantile, c(.025, .975), names = FALSE))
  kicked <- plays$actual[i] == "kick"
  list(
    rows = data.frame(row = i, p_convert = p[, 1], p_low = q(p)[, 1], p_high = q(p)[, 2],
                      wp_convert_real = wp$convert[, 1], wp_fail_real = wp$fail[, 1],
                      wp_punt_real = punt[, 1], wp_fg_make_real = make[, 1],
                      gap = gaps$main[, 1], gap_low = q(gaps$main)[, 1],
                      gap_high = q(gaps$main)[, 2],
                      go_share = rowMeans(gaps$main[, -1, drop = FALSE] > 0),
                      gap_exact = gaps$exact[, 1],
                      go_share_exact = rowMeans(gaps$exact[, -1, drop = FALSE] > 0),
                      p_convert_linear = p_lin[, 1], gap_linear = gaps$linear[, 1],
                      go_share_linear = rowMeans(gaps$linear[, -1, drop = FALSE] > 0)),
    # Expected wins lost in each refit, for a range on the totals
    lost_kick = sapply(gaps, \(g) colSums(pmax(g[kicked, , drop = FALSE], 0))),
    lost_go   = sapply(gaps, \(g) colSums(pmax(-g[!kicked, , drop = FALSE], 0))))
}
res <- mclapply(spots, score_spot, mc.cores = n_cores)
stopifnot(!sapply(res, inherits, "try-error"))
rows <- bind_rows(lapply(res, `[[`, "rows")) |> arrange(row)
stopifnot(rows$row == seq_len(nrow(plays)), !anyNA(select(rows, -wp_punt_real)),
          is.na(rows$wp_punt_real) == (plays$yardline_100 < min_punt_yl))
lost_kick <- Reduce(`+`, lapply(res, `[[`, "lost_kick"))
lost_go   <- Reduce(`+`, lapply(res, `[[`, "lost_go"))

label_of <- function(go_share) case_when(go_share >= confident     ~ "confident go",
                                         go_share <= 1 - confident ~ "confident kick",
                                         .default = "toss-up")
plays <- bind_cols(plays, select(rows, -row)) |> mutate(
  p_fg = drop(plogis(X_fg %*% coef(fg_fit))),
  rec = if_else(gap > 0, "go", "kick"),
  label = label_of(go_share), label_exact = label_of(go_share_exact),
  label_linear = label_of(go_share_linear),
  # A gap over 1 point is the paper's "clear" cutoff. Kept apart from the label:
  # the label says how sure the model is, this says whether the choice matters.
  matters = abs(gap) > 0.01)

# ---- Do the labels hold up under other conversion models? ---------------------------
# The bootstrap only covers sampling error within one kind of model. These checks swap
# the model for the chance of converting.
rf <- ranger(factor(converted) ~ ydstogo + yardline_100 + off_str + def_str + trailing_late,
             data = d$go_plays, probability = TRUE, num.trees = 500, min.node.size = 100,
             seed = seed, num.threads = n_cores)
third_fit <- glm(conv_formula, data = d$third_plays, family = binomial)
all_i <- seq_len(nrow(plays)); kick <- best_kick(plays$p_fg, plays$wp_punt_real, plays$wp_fg_make_real,
                                                plays$wp_fg_miss_clock)
gap_with <- function(p) go_value(unname(p), plays$wp_convert_real, plays$wp_fail_real) - kick
plays$gap_rf    <- gap_with(predict(rf, plays)$predictions[, "1"])
plays$gap_third <- gap_with(predict(third_fit, plays, type = "response"))
plays <- plays |> mutate(
  # Same call from the spline, random forest, and third-down models
  models_agree = (gap_rf > 0) == (gap > 0) & (gap_third > 0) == (gap > 0))

# ---- How much does each choice about realistic results matter? ------------------------
one <- matrix(1, n_games, 1); times_one <- times_for(one)
kicks_td7 <- kickoff_shares(d$kickoffs, d$all_games, one)
kicks_one <- c(kicks_td7, list(tries = try_shares(d$tries, d$all_games, one)))
realistic_point <- function(use, times, kicks) {
  conv <- pick_conversions(d$conv_results, use)
  r <- mclapply(spots, \(i) { w <- realistic_wp(i, d, conv, one, times, kicks)
                              cbind(i, w$convert, w$fail,
                                    realistic_punt(i, d, one, kicks, clock = !is.null(times))) },
                mc.cores = n_cores)
  r <- do.call(rbind, r); r <- r[order(r[, 1]), ]
  list(convert = r[, 2], fail = r[, 3], punt = r[, 4])
}
p <- plays$p_convert
gap_point <- function(use, times = times_one, kicks = kicks_one) {
  r <- realistic_point(use, times, kicks)
  make <- if (is.null(times)) plays$wp_fg_make
          else if (is.null(kicks)) d$at_25$fg_make else plays$wp_fg_make_real
  miss <- if (is.null(times)) plays$wp_fg_miss else plays$wp_fg_miss_clock
  go_value(p, r$convert, r$fail) - best_kick(plays$p_fg, r$punt, make, miss)
}
plays$gap_td_7     <- gap_point("main", kicks = kicks_td7)
plays$gap_kick_25  <- gap_point("main", kicks = NULL)
plays$gap_no_clock <- gap_point("main", NULL, NULL)
sensitivity <- list(
  "Main"                            = plays$gap,
  "Touchdowns worth 7"              = plays$gap_td_7,
  "Touchdowns 7, kickoffs to 25"    = plays$gap_kick_25,
  "Also no clock"                   = plays$gap_no_clock,
  "Conversions from 4th downs only" = gap_point("fourth"),
  "Conversions from 3rd downs only" = gap_point("third"),
  "Also exact yards"                = plays$gap_exact)

# ---- Save ------------------------------------------------------------------------
dir.create("output", showWarnings = FALSE)
write.csv(plays, "output/recommendations.csv", row.names = FALSE)
saveRDS(list(conv_fit = coef(conv_fit), conv_boot = conv_boot, lin_fit = coef(lin_fit),
             lin_boot = lin_boot, conv_terms = delete.response(terms(conv_fit)),
             fg_fit = coef(fg_fit), fg_boot = fg_boot, confident = confident),
        "output/bootstrap_models.rds")

# ---- Summary ---------------------------------------------------------------------
show <- function(title, x) { cat("\n", title, "\n", sep = ""); print(as.data.frame(x), row.names = FALSE) }
pct <- function(x) round(100 * mean(x), 1)
lost_when <- function(gap, who) sum(pmax(if (who == "kick") gap else -gap, 0)[plays$actual == who])
total <- function(x) sprintf("%.1f (%.1f to %.1f)", x[1], quantile(x[-1], .025), quantile(x[-1], .975))
n_total <- nrow(plays)

show("Versions (95% bootstrap range in parentheses)", data.frame(
  version = c("main", "exact", "linear"),
  says_go = c(pct(plays$gap > 0), pct(plays$gap_exact > 0), pct(plays$gap_linear > 0)),
  toss_up = c(pct(plays$label == "toss-up"), pct(plays$label_exact == "toss-up"),
              pct(plays$label_linear == "toss-up")),
  wins_lost_kicking = apply(lost_kick[, c("main", "exact", "linear")], 2, total),
  wins_lost_going   = apply(lost_go[, c("main", "exact", "linear")], 2, total)))
show("Which part of the change matters", data.frame(
  results_used = names(sensitivity), says_go = sapply(sensitivity, \(g) pct(g > 0)),
  wins_lost_kicking = round(sapply(sensitivity, lost_when, who = "kick"), 1),
  wins_lost_going   = round(sapply(sensitivity, lost_when, who = "go"), 1)))
show("Labels", plays |> group_by(label) |> summarise(
  plays = n(), share = round(100 * n() / n_total, 1), teams_went = pct(actual == "go"),
  gap_over_1pt = pct(matters), both_models_agree = pct(models_agree)))
show("By yards to go, % of plays (10 = 10 or more)", plays |>
  group_by(ydstogo = pmin(ydstogo, 10)) |> summarise(
    plays = n(), go = pct(label == "confident go"), toss_up = pct(label == "toss-up"),
    kick = pct(label == "confident kick"), says_go = pct(gap > 0),
    says_go_exact = pct(gap_exact > 0), teams_went = pct(actual == "go")))
show("Expected wins lost by kicking when the model said go", plays |>
  filter(actual == "kick", gap > 0) |> group_by(label) |> summarise(
    plays = n(), wins_lost = round(sum(gap), 1),
    wins_lost_models_agree = round(sum(gap[models_agree]), 1)))

timing <- function(x) sapply(situations, \(s) mean(x$elapsed[x$situation == s]))
count_down <- function(k) sapply(situations, \(s) sum(d$clock_plays$situation == s & d$clock_plays$down == k))
show("Seconds after a conversion, by situation", data.frame(
  situation = situations, fourths = count_down(4), thirds_added = count_down(3),
  avg_secs = round(timing(d$clock_plays), 1)))
show("Effect of real kickoffs, by season", plays |> group_by(season) |> summarise(
  says_go_25 = pct(gap_kick_25 > 0), says_go = pct(gap_td_7 > 0), teams_went = pct(actual == "go"),
  avg_change_in_gap = round(100 * mean(gap_td_7 - gap_kick_25), 3)))
show("Effect of the clock, by situation", plays |> group_by(situation) |> summarise(
  plays = n(), says_go_no_clock = pct(gap_no_clock > 0), says_go = pct(gap_kick_25 > 0),
  teams_went = pct(actual == "go"), toss_up = pct(label == "toss-up"),
  avg_change_in_gap = round(100 * mean(gap_kick_25 - gap_no_clock), 2)))
show("Effect of real tries after touchdowns, 4th quarter, by score", plays |> filter(qtr == 4) |>
  mutate(down_by = case_when(score_differential == -8 ~ "8", score_differential == -7 ~ "7",
                             score_differential == -5 ~ "5", score_differential < 0 ~ "other",
                             .default = "tied or ahead")) |>
  group_by(down_by, last_5 = game_seconds_remaining <= 300) |> summarise(
    plays = n(), says_go_td_7 = pct(gap_td_7 > 0), says_go = pct(gap > 0),
    avg_change_in_gap = round(100 * mean(gap - gap_td_7), 2), .groups = "drop"))
