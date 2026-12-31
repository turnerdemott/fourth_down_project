# fourth_down_project

A follow-up to [fourth_down_econ_project](https://github.com/turnerdemott/fourth_down_econ_project), which asked whether NFL coaches go for it on fourth down as often as win probability says they should.

This project builds on that one and aims to add:

- More data, including college football and the postseason
- An interactive visual dashboard
- Live fourth-down recommendations during games

## Confidence ranges on recommendations

The original project labels every fourth down "go" or "kick," however close the call. This step adds a range to each one.

```sh
Rscript R/01_prepare_data.R   # downloads play-by-play, rebuilds the original pipeline (~1 min)
Rscript R/02_bootstrap.R      # 1,000 refits, writes output/recommendations.csv (~20 sec)
Rscript R/03_compare_shapes.R # optional: tests other shapes for yards to go
Rscript R/04_compare_downs.R  # optional: compares third- and fourth-down results
```

The conversion model lets yards to go follow a flexible curve (a natural spline with knots at 2 and 5 yards). The original model assumed every extra yard cuts the conversion odds by the same percentage, which overpredicted 4th-and-3 (56% vs. 51% actual). The original version is bootstrapped alongside it, in the columns ending in `_linear`.

The original also assumed that a conversion gains exactly the yards needed, that a failure leaves the ball in place, that every punt lands at the average spot, and that no time comes off the clock. The main version now averages win probability over real results from similar plays:

- **Going for it:** about 200 plays with similar yards to go and field position.
- **Conversions:** fourth downs only through 7 yards to go. From 8 yards on, fourth-down conversions are too scarce to match on field position, so third downs are added. Otherwise third downs are only a check for selection bias. After matching on yards to go and field position, fourth-down conversions gain about 0.6 yards less than third downs at 1 yard and 1 to 2 yards more from 2 to 7 yards. That could be selection or a real difference in how defenses play fourth down.
- **Failures:** fourth downs only, including turnovers and returns. Third-down failures are not comparable, because teams that can still kick settle for short gains and throw fewer interceptions.
- **Punts:** about 500 punts from the closest field positions. Every result counts, including muffs the kicking team recovers, blocks, touchdowns for either side, and safeties. All teams get a league-average punter and returner for now.
- **Clock:** after a conversion the clock usually keeps running, for about 36 seconds in most of the game and less when a team is hurrying. The time depends on the time left and, in the 4th quarter, the score. The model uses the average for most of the game and the full spread of real times in the last 2 minutes of each half. Third downs are added in situations with fewer than 200 fourth-down conversions. Every other result stops the clock and uses one average time. If time runs out, the result is a win, a loss, or 50/50 when tied; at halftime, the second half starts.

Columns ending in `_exact` keep the original assumptions with the spline.

Whole games are drawn with replacement, and the conversion model, the field goal model, the results of going for it and punting, and the time used after conversions are re-estimated on each draw. Each play is labeled by how often the refits agree:

- **Confident go:** at least 95% of refits say go
- **Confident kick:** at least 95% say kick
- **Toss-up:** everything else

`matters` is a separate column that marks gaps over 1 percentage point of win probability.

The ranges cover sampling error in those pieces only. They do not cover error in the win probability model, differences between punters and returners, selection in which fourth downs teams attempt, or the other choices in the conversion model, such as which predictors it uses. `models_agree` shows whether a random forest and a third-down model give the same recommendation.

| Version | Model says go | Toss-ups | Expected wins lost by kicking (95% range) |
|---|---|---|---|
| Spline, realistic results, clock (main) | 47.0% | 14.0% | 177 (150 to 213) |
| Spline, exact yards | 38.8% | 10.6% | 121 (103 to 145) |
| Original (linear, exact yards) | 41.5% | 8.9% | 145 (126 to 168) |

As a check for selection bias, learning conversion yardage from third downs only gives 160 wins. The `gap_no_clock` column has the main version without the clock.
