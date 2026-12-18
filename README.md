# Free Throws Under Pressure

**Do NBA players shoot free throws worse when the game is on the line?**

Using every regular-season free throw from 2015-16 to 2024-25 (522,792 shots), we compared each player's free-throw percentage in pressure situations with his own percentage in normal situations.

**Short answer:** yes, a little. Compared with their own normal FT%, players shoot on average about **1.1 percentage points worse** under pressure (95% CI −2.10 to −0.19, p = 0.020, 161 players). The league-wide pooled numbers suggest the opposite, because better shooters take more of the pressure free throws.

Final project for **Applied Statistics I** at **New College of Florida**, Fall 2026.

**Full analysis:** [`final_project_analysis.md`](final_project_analysis.md) (readable on GitHub), or download [`final_project_analysis.html`](final_project_analysis.html) and open it in a browser.

## Definition of pressure

A free throw is a **pressure** free throw if all three are true:

- it is taken in the 4th quarter or overtime,
- there are **60 seconds or less** left on the clock, and
- the score margin before the shot is **5 points or less**.

Every other free throw is **normal**. Technical and flagrant free throws are excluded.

## Data

NBA play-by-play data (stats.nba.com) from [github.com/shufinskiy/nba_data](https://github.com/shufinskiy/nba_data): regular-season files `nbastats_2015` to `nbastats_2024` (seasons 2015-16 to 2024-25).

- **Shot level:** 522,792 free throws by 1,358 players (17,027 of them under pressure).
- **Player level:** players with at least 100 normal **and** at least 30 pressure free throws: 161 players.

The raw files (about 940 MB unpacked) are not included in this repository. The extracted free-throw dataset (`data/derived/free_throws.csv.gz`, one row per free throw) is included, so the analysis runs without downloading anything.

## Methods

| Question | Unit | Method |
|---|---|---|
| Is the league-wide FT% different under pressure? | free throw | Pooled FT% and chi-square test (descriptive only, since shots are not independent) |
| Does the **same player** shoot worse under pressure? *(primary)* | player | Paired t-test on d = pressure FT% − normal FT% |
| Does the change depend on shooting ability? | player | Ability thirds (one-sample t-tests with Bonferroni correction, one-way ANOVA) and linear regression of d on centered normal FT%, with a split-half check for mathematical coupling |
| Do the results depend on our choices? | player | Robustness checks: other attempt minimums, other pressure windows, excluding the COVID seasons |

## Results

| Analysis | Result |
|---|---|
| Pooled FT% | Normal 77.17%, pressure 78.28%. The same shooters would be expected to make 80.08% at their own normal rates. |
| Paired t-test (primary) | Mean change −1.14 points, 95% CI [−2.10, −0.19], t = −2.36, df = 160, p = 0.020. 72 of 161 players shot the same or better. |
| Ability thirds | Lower +0.17, middle −1.62, upper −1.99 points. Only the upper third is significant after Bonferroni (p = 0.017). ANOVA across thirds: p = 0.15. |
| Regression | Slope −0.13 (95% CI [−0.28, 0.01], p = 0.074), R² = 0.02. After removing coupling: slope −0.10 (p = 0.16). There is no reliable evidence that ability predicts the size of the drop. |
| Robustness | All 8 versions show a significant drop of 1.1 to 2.0 points. |

<p align="center">
  <img src="figures/pooled_ft_bar_chart.png" width="420" alt="Pooled FT%: normal 77.17% vs. pressure 78.28%">
  <img src="figures/distributions-3.png" width="420" alt="Histogram of each player's pressure FT% minus normal FT%">
</p>

**Limitations:** the data are observational (who gets fouled late in close games is not random), shots by the same player or in the same game are correlated, pressure FT% based on as few as 31 attempts is noisy, and the 161 players are frequent late-game shooters rather than all NBA players.

## How to reproduce

Requirements: R (tested with R 4.6.1) with `rmarkdown`, `knitr`, `data.table` and `ggplot2`, plus `R.utils` when reading the `.gz` file. Missing packages are installed automatically when you knit. To render outside RStudio you also need [pandoc](https://pandoc.org).

**Option 1: quick (uses the included free-throw dataset)**

Open `final_project_analysis.Rmd` in RStudio and click **Knit**, or run:

```r
rmarkdown::render("final_project_analysis.Rmd", output_format = "all")
```

**Option 2: full rebuild from the raw play-by-play**

Download and unpack the 10 season files into `data/raw/`:

```sh
cd data/raw
for y in $(seq 2015 2024); do
  curl -L -O "https://github.com/shufinskiy/nba_data/raw/main/datasets/nbastats_${y}.tar.xz"
  tar -xf "nbastats_${y}.tar.xz" && rm "nbastats_${y}.tar.xz"
done
```

Then knit as in option 1. When all 10 `nbastats_*.csv` files are present, the free-throw dataset is rebuilt from them (and `free_throws.csv.gz` is rewritten). Otherwise the included `.gz` file is used.

Both options write the derived tables to `data/derived/` and the figures to `figures/`.

## Repository structure

```
├── final_project_analysis.Rmd   # the full analysis (source)
├── final_project_analysis.md    # rendered for GitHub
├── final_project_analysis.html  # rendered report (download to view)
├── data/
│   ├── raw/                     # raw nbastats_*.csv files go here (not tracked)
│   └── derived/
│       ├── free_throws.csv.gz           # one row per free throw (522,792 rows)
│       ├── players.csv                  # 161 players: attempts, FT%, change, ability third
│       ├── players_by_ability_third.csv # t-tests by ability third
│       ├── pooled_ft_results.csv        # pooled FT%, normal vs. pressure
│       └── results_by_season.csv        # pooled FT% by season
└── figures/                     # figures produced by the analysis
```

## Team

Naomi Woerner, Brian, Shane and Sydney.

Naomi Woerner built the free-throw dataset and the pressure definition and worked on the statistical analysis with Brian. Shane and Sydney led the literature review (Toma, 2017; Cao, Price & Stone, 2011).

## References

- Cao, Z., Price, J., & Stone, D. F. (2011). Performance under pressure in the NBA. *Journal of Sports Economics, 12*(3), 231–252.
- Toma, M. (2017). Missed shots at the free-throw line: Analyzing the determinants of choking under pressure. *Journal of Sports Economics, 18*(6), 539–559. https://doi.org/10.1177/1527002515593779
- Play-by-play data: [shufinskiy/nba_data](https://github.com/shufinskiy/nba_data).

## License

The **code** in this repository is released under the [MIT License](LICENSE). The license covers the code only. It does **not** cover the NBA data: the play-by-play data and the derived files in `data/derived/` come from [shufinskiy/nba_data](https://github.com/shufinskiy/nba_data) (originally stats.nba.com) and remain subject to their sources' terms.
