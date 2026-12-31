# Bootstraps the conversion and field goal models to put a range on every
# fourth-down recommendation. The main conversion model lets yards to go follow a
# flexible curve (natural spline). The original paper's straight-line version is
# bootstrapped on the same draws for comparison (columns ending in _linear).
# Run from the project root, after 01_prepare_data.R: Rscript R/02_bootstrap.R
# Output: output/recommendations.csv  one row per fourth down
#         output/bootstrap_models.rds  refit coefficients, reusable on new plays

suppressPackageStartupMessages({ library(dplyr); library(ranger); library(parallel)
                              library(splines) })

# ---- Settings -----------------------------------------------------------------
n_boot    <- 1000   # number of refits
confident <- 0.95   # share of refits that must agree to call a play confident
seed      <- 2026
n_cores   <- max(1, min(4, detectCores() - 2, na.rm = TRUE))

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
# All models use the same draw. Draws are made up front so results do not depend
# on the number of cores.
set.seed(seed)
n_games <- length(d$all_games)
draws <- replicate(n_boot, tabulate(sample.int(n_games, replace = TRUE), n_games))
conv_game <- match(d$go_plays$game_id, d$all_games)
fg_game   <- match(d$fg_attempts$game_id, d$all_games)
X_conv <- model.matrix(conv_fit); y_conv <- conv_fit$y
X_lin  <- model.matrix(lin_fit)
X_fg   <- model.matrix(fg_fit);   y_fg   <- fg_fit$y
stopifnot(nrow(X_conv) == length(conv_game), nrow(X_fg) == length(fg_game))

refit <- function(b) {
  m <- glm.fit(X_conv, y_conv, weights = draws[conv_game, b], family = binomial())
  l <- glm.fit(X_lin,  y_conv, weights = draws[conv_game, b], family = binomial())
  k <- glm.fit(X_fg,   y_fg,   weights = draws[fg_game, b],   family = binomial())
  c(m$coefficients, l$coefficients, k$coefficients,
    ok = m$converged && l$converged && k$converged)
}
fits <- do.call(rbind, mclapply(seq_len(n_boot), refit, mc.cores = n_cores))
stopifnot(nrow(fits) == n_boot, all(fits[, "ok"] == 1), !anyNA(fits))
conv_boot <- fits[, seq_len(ncol(X_conv))]
lin_boot  <- fits[, ncol(X_conv) + seq_len(ncol(X_lin))]
fg_boot   <- fits[, ncol(X_conv) + ncol(X_lin) + 1:2]

# ---- Gap = win probability of going minus the best kick ---------------------------
# p and p_fg can be vectors (one value per play) or matrices (plays x refits).
gap_from <- function(df, p, p_fg) {
  go   <- p * df$wp_convert + (1 - p) * df$wp_fail
  fg   <- p_fg * df$wp_fg_make + (1 - p_fg) * df$wp_fg_miss
  punt <- fg; punt[] <- df$wp_punt          # same shape as fg
  go - pmax(fg, punt, na.rm = TRUE)
}
X_all    <- model.matrix(delete.response(terms(conv_fit)), plays)
X_lin_all <- model.matrix(delete.response(terms(lin_fit)), plays)
X_fg_all <- cbind(1, plays$fg_dist)
stopifnot(nrow(X_all) == nrow(plays))

plays$p_fg <- drop(plogis(X_fg_all %*% coef(fg_fit)))

# Estimate, range, and label for every play under one conversion model.
# Works in chunks, so the full plays x refits table is never held in memory.
# lost_kick / lost_go: expected wins lost in each refit, for a range on the totals.
score_plays <- function(X, est, boot) {
  chunks <- split(seq_len(nrow(plays)), ceiling(seq_len(nrow(plays)) / 2000))
  res <- mclapply(chunks, function(i) {
    p   <- plogis(X[i, , drop = FALSE] %*% t(boot))
    pfg <- plogis(X_fg_all[i, , drop = FALSE] %*% t(fg_boot))
    g   <- gap_from(plays[i, ], p, pfg)
    q   <- function(m) t(apply(m, 1, quantile, c(.025, .975), names = FALSE))
    qp <- q(p); qg <- q(g); kicked <- plays$actual[i] == "kick"
    list(rows = data.frame(p_low = qp[, 1], p_high = qp[, 2], gap_low = qg[, 1],
                           gap_high = qg[, 2], go_share = rowMeans(g > 0)),
         lost_kick = colSums(pmax(g[kicked, , drop = FALSE], 0)),
         lost_go   = colSums(pmax(-g[!kicked, , drop = FALSE], 0)))
  }, mc.cores = n_cores)
  p <- drop(plogis(X %*% est))
  rows <- bind_cols(p_convert = p, gap = gap_from(plays, p, plays$p_fg),
                    bind_rows(lapply(res, `[[`, "rows"))) |>
    mutate(rec   = if_else(gap > 0, "go", "kick"),
           label = case_when(go_share >= confident     ~ "confident go",
                             go_share <= 1 - confident ~ "confident kick",
                             .default = "toss-up"))
  list(rows = rows, lost_kick = Reduce(`+`, lapply(res, `[[`, "lost_kick")),
       lost_go = Reduce(`+`, lapply(res, `[[`, "lost_go")))
}
main   <- score_plays(X_all,     coef(conv_fit), conv_boot)
linear <- score_plays(X_lin_all, coef(lin_fit),  lin_boot)

plays <- bind_cols(plays, main$rows,
                   linear$rows |> select(p_convert, gap, go_share, label) |>
                     rename_with(\(x) paste0(x, "_linear"))) |>
  # A gap over 1 point is the paper's "clear" cutoff. Kept apart from the label:
  # the label says how sure the model is, this says whether the choice matters.
  mutate(matters = abs(gap) > 0.01)

# ---- Do the labels hold up under other conversion models? ---------------------------
# The bootstrap only covers sampling error within one kind of model. These checks swap the model.
rf <- ranger(factor(converted) ~ ydstogo + yardline_100 + off_str + def_str + trailing_late,
             data = d$go_plays, probability = TRUE, num.trees = 500, min.node.size = 100,
             seed = seed, num.threads = n_cores)
third_fit <- glm(conv_formula, data = d$third_plays, family = binomial)
plays$gap_rf    <- gap_from(plays, predict(rf, plays)$predictions[, "1"], plays$p_fg)
plays$gap_third <- gap_from(plays, unname(predict(third_fit, plays, type = "response")), plays$p_fg)
plays <- plays |> mutate(
  # Same call from the spline, random forest, and third-down models
  models_agree = (gap_rf > 0) == (gap > 0) & (gap_third > 0) == (gap > 0))

# ---- Save ------------------------------------------------------------------------
dir.create("output", showWarnings = FALSE)
write.csv(plays, "output/recommendations.csv", row.names = FALSE)
saveRDS(list(conv_fit = coef(conv_fit), fg_fit = coef(fg_fit),
             conv_boot = conv_boot, lin_fit = coef(lin_fit), lin_boot = lin_boot,
             conv_terms = delete.response(terms(conv_fit)), fg_boot = fg_boot, confident = confident),
        "output/bootstrap_models.rds")

# ---- Summary ---------------------------------------------------------------------
show <- function(title, x) { cat("\n", title, "\n", sep = ""); print(as.data.frame(x), row.names = FALSE) }
n_total <- nrow(plays)
cat("Model says go on", round(100 * mean(plays$gap > 0), 1), "% of", nrow(plays), "plays\n")
cat("Median width of 95% range: conversion", round(100 * median(plays$p_high - plays$p_low), 1),
    "points, gap", round(100 * median(plays$gap_high - plays$gap_low), 2), "WP points\n")
show("Labels", plays |> group_by(label) |> summarise(
  plays = n(), share = round(100 * n() / n_total, 1),
  teams_went = round(100 * mean(actual == "go"), 1),
  gap_over_1pt = round(100 * mean(matters), 1),
  rf_agrees = round(100 * mean((gap_rf > 0) == (gap > 0)), 1),
  third_agrees = round(100 * mean((gap_third > 0) == (gap > 0)), 1),
  both_agree = round(100 * mean(models_agree), 1)))
show("By yards to go, % of plays (10 = 10 or more)", plays |>
  group_by(ydstogo = pmin(ydstogo, 10)) |> summarise(
    plays = n(), go = round(100 * mean(label == "confident go"), 1),
    toss_up = round(100 * mean(label == "toss-up"), 1),
    kick = round(100 * mean(label == "confident kick"), 1),
    teams_went = round(100 * mean(actual == "go"), 1)))
show("Expected wins lost by kicking when the model said go", plays |>
  filter(actual == "kick", gap > 0) |> group_by(label) |> summarise(
    plays = n(), wins_lost = round(sum(gap), 1),
    wins_lost_models_agree = round(sum(gap[models_agree]), 1)))
show("Expected wins lost by going when the model said kick", plays |>
  filter(actual == "go", gap <= 0) |> group_by(label) |>
  summarise(plays = n(), wins_lost = round(-sum(gap), 1)))

total <- function(gap, boot) sprintf("%.1f (%.1f to %.1f)", gap,
                                     quantile(boot, .025), quantile(boot, .975))
lost <- function(gap, who) sum(pmax(if (who == "kick") gap else -gap, 0)[plays$actual == who])
show("Spline vs. the paper's linear model (95% bootstrap range in parentheses)", data.frame(
  model = c("spline", "linear"),
  says_go = round(100 * c(mean(plays$gap > 0), mean(plays$gap_linear > 0)), 1),
  toss_up = round(100 * c(mean(plays$label == "toss-up"), mean(plays$label_linear == "toss-up")), 1),
  wins_lost_kicking = c(total(lost(plays$gap, "kick"), main$lost_kick),
                        total(lost(plays$gap_linear, "kick"), linear$lost_kick)),
  wins_lost_going = c(total(lost(plays$gap, "go"), main$lost_go),
                      total(lost(plays$gap_linear, "go"), linear$lost_go))))
show("Labels: linear (rows) vs. spline (columns)",
     as.data.frame.matrix(table(plays$label_linear, plays$label)) |>
       tibble::rownames_to_column("linear"))
