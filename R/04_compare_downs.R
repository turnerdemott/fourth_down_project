# Can third downs stand in for fourth downs when estimating where the ball ends up?
# Matches plays on yards to go and field position, then compares the two downs.
# Goal-to-go plays are left out of conversions: converting there is always a touchdown.
# Standard errors are clustered by game.
# Run from the project root: Rscript R/04_compare_downs.R

suppressPackageStartupMessages(library(dplyr))
source("R/load_pbp.R")
x <- load_pbp_cached(2016:2025, cols = c(
  "game_id", "season", "qtr", "down", "ydstogo", "yardline_100", "posteam", "play_type",
  "yards_gained", "touchdown", "td_team", "interception", "fumble_lost",
  "third_down_converted", "fourth_down_converted", "score_differential",
  "game_seconds_remaining")) |>
  filter(down %in% 3:4, play_type %in% c("pass", "run"), qtr <= 4) |>
  mutate(fourth = as.integer(down == 4),
         converted = if_else(down == 4, fourth_down_converted, third_down_converted),
         turnover = as.integer(interception == 1 | fumble_lost == 1),
         late_trail = score_differential < 0 & game_seconds_remaining <= 300,
         extra = pmax(yards_gained - ydstogo, 0), td = as.integer(touchdown == 1 & td_team == posteam),
         td = coalesce(td, 0L), long = as.integer(extra >= 10),
         ytg = cut(ydstogo, c(0, 1, 2, 3, 5, 7, 10, Inf),
                   c("1", "2", "3", "4-5", "6-7", "8-10", "11+")),
         field = cut(yardline_100, c(0, 5, 10, 20, 30, 40, 50, 60, 75, 100)))

compare <- function(df, y) {
  m <- lm(df[[y]] ~ df$fourth + interaction(factor(df$ydstogo |> pmin(15)), df$field, drop = TRUE))
  X <- model.matrix(m); X <- X[, !is.na(coef(m)), drop = FALSE]
  bread <- chol2inv(chol(crossprod(X)))
  meat <- crossprod(rowsum(X * resid(m), df$game_id))
  se <- sqrt((bread %*% meat %*% bread)[2, 2]); b <- unname(coef(m)[2])
  data.frame(outcome = y, third = sum(df$fourth == 0), fourth = sum(df$fourth == 1),
             diff = round(b, 3), se = round(se, 3), z = round(b / se, 1))
}
by_ytg <- function(df, y) bind_rows(lapply(split(df, droplevels(df$ytg)), compare, y = y), .id = "ytg")

conv <- x |> filter(converted == 1, ydstogo < yardline_100)
fail <- x |> filter(converted == 0)
cat("Difference = fourth minus third, matched on yards to go and field position\n")
cat("\nCONVERSIONS: all distances\n")
print(bind_rows(lapply(c("extra", "td", "long"), compare, df = conv)))
cat("\nCONVERSIONS: not trailing late\n")
print(bind_rows(lapply(c("extra", "td", "long"), compare, df = filter(conv, !late_trail))))
cat("\nCONVERSIONS: yards beyond the sticks, by yards to go\n"); print(by_ytg(conv, "extra"))
cat("\nFAILURES: turnovers, by yards to go\n"); print(by_ytg(fail, "turnover"))
cat("\nFAILURES without a turnover: yards gained, by yards to go\n")
print(by_ytg(filter(fail, turnover == 0), "yards_gained"))
