# Compares shapes for yards to go in the conversion model on held-out games.
# Run from the project root, after 01_prepare_data.R: Rscript R/03_compare_shapes.R

suppressPackageStartupMessages({ library(dplyr); library(splines) })
d <- readRDS("data/prepared.rds"); g <- d$go_plays
shapes <- list(
  linear          = converted ~ ydstogo,
  log             = converted ~ log(ydstogo),
  spline_1_knot   = converted ~ ns(ydstogo, knots = 3,          Boundary.knots = c(1, 10)),
  spline_2_knots  = converted ~ ns(ydstogo, knots = c(2, 5),    Boundary.knots = c(1, 10)),  # used
  spline_3_knots  = converted ~ ns(ydstogo, knots = c(2, 4, 7), Boundary.knots = c(1, 10)))
shapes <- lapply(shapes, update, . ~ . + yardline_100 + off_str + def_str + trailing_late)

# 10-fold cross-validation, repeated 10 times. Games stay together.
set.seed(2026)
loss <- sapply(shapes, \(x) numeric(nrow(g)))
for (rep in 1:10) {
  fold <- sample(rep_len(1:10, length(d$all_games)))[match(g$game_id, d$all_games)]
  for (k in 1:10) for (s in names(shapes)) {
    out <- fold == k
    p <- predict(glm(shapes[[s]], data = g[!out, ], family = binomial), g[out, ], type = "response")
    y <- g$converted[out]
    loss[out, s] <- loss[out, s] - (y * log(p) + (1 - y) * log(1 - p)) / 10
  }
}
# Improvement over linear, with a standard error that respects games
better <- t(sapply(names(shapes), function(s) {
  by_game <- tapply(loss[, "linear"] - loss[, s], g$game_id, sum)
  c(sum(by_game), sqrt(length(by_game) * var(by_game))) / nrow(g)
}))
cat("Held-out log loss (lower is better)\n")
print(data.frame(log_loss = round(colMeans(loss), 5), gain_vs_linear = round(better[, 1], 5),
                 gain_se = round(better[, 2], 5),
                 AIC = sapply(shapes, \(f) round(AIC(glm(f, data = g, family = binomial)), 1))))

fits <- lapply(shapes, glm, data = g, family = binomial)
cat("\nActual vs. predicted conversion % by yards to go (10 = 10 or more)\n")
bind_cols(g, sapply(fits, fitted)) |> group_by(ydstogo = pmin(ydstogo, 10)) |>
  summarise(attempts = n(), actual = mean(converted), across(all_of(names(shapes)), mean)) |>
  mutate(across(-c(ydstogo, attempts), \(x) round(100 * x, 1))) |>
  as.data.frame() |> print(row.names = FALSE)
