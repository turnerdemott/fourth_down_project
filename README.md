# fourth_down_project

A follow-up to [fourth_down_econ_project](https://github.com/turnerdemott/fourth_down_econ_project), which asked whether NFL coaches go for it on fourth down as often as win probability says they should.

This project builds on that one and aims to add:

- More data, including college football and the postseason
- An interactive visual dashboard
- Live fourth-down recommendations during games

## Confidence ranges on recommendations

The original project labels every fourth down "go" or "kick," however close the call. This step adds a range to each one.

```sh
Rscript R/01_prepare_data.R   # downloads play-by-play, rebuilds the original pipeline (~2 min)
Rscript R/02_bootstrap.R      # 1,000 refits, writes output/recommendations.csv (~15 sec)
Rscript R/03_compare_shapes.R # optional: tests other shapes for yards to go
```

The conversion model lets yards to go follow a flexible curve (a natural spline with knots at 2 and 5 yards). The original model assumed every extra yard cuts the conversion odds by the same percentage, which overpredicted 4th-and-3 (56% vs. 51% actual). The original version is bootstrapped alongside it, in the columns ending in `_linear`.

Whole games are drawn with replacement, and the conversion and field goal models are refit on each draw. Each play is labeled by how often the refits agree:

- **Confident go:** at least 95% of refits say go
- **Confident kick:** at least 95% say kick
- **Toss-up:** everything else

`matters` is a separate column that marks gaps over 1 percentage point of win probability.

The ranges cover sampling error in those two models only. They do not cover error in the punt or win probability models, selection in which fourth downs teams attempt, or the other choices in the conversion model, such as which predictors it uses. `models_agree` shows whether a random forest and a third-down model give the same recommendation.

| Conversion model | Model says go | Toss-ups | Expected wins lost by kicking (95% range) |
|---|---|---|---|
| Spline | 38.8% | 10.6% | 121 (103 to 145) |
| Original (linear) | 41.5% | 8.9% | 145 (126 to 168) |
