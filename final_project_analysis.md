Free Throws Under Pressure: Data Analysis
================
Naomi Woerner, Brian, Shane, Sydney

- [How to run this file](#how-to-run-this-file)
- [Research question and hypotheses](#research-question-and-hypotheses)
- [1. Building the free-throw
  dataset](#1-building-the-free-throw-dataset)
- [2. Pooled results (unit = one free
  throw)](#2-pooled-results-unit--one-free-throw)
  - [Pooled FT% by season](#pooled-ft-by-season)
  - [Why does the pooled FT% go *up* under
    pressure?](#why-does-the-pooled-ft-go-up-under-pressure)
- [3. Forming the player sample (unit = one
  player)](#3-forming-the-player-sample-unit--one-player)
  - [Sample distributions](#sample-distributions)
- [4. Paired t-test (primary
  analysis)](#4-paired-t-test-primary-analysis)
- [5. Change by ability group (unit = one
  player)](#5-change-by-ability-group-unit--one-player)
- [6. Linear regression: does ability predict the
  change?](#6-linear-regression-does-ability-predict-the-change)
  - [Mathematical coupling / regression to the
    mean](#mathematical-coupling--regression-to-the-mean)
- [7. Robustness checks](#7-robustness-checks)
- [8. Summary](#8-summary)
- [Session info](#session-info)

## How to run this file

There are two ways to run the analysis:

- **Quick (no download needed):** just knit. If the raw play-by-play
  files are not in `data/raw/`, the free-throw dataset is read from
  `data/derived/free_throws.csv.gz` (one row per free throw), which is
  included in the repository.
- **Full rebuild from the raw data:** download the 10 regular-season
  files `nbastats_2015` … `nbastats_2024` from
  [shufinskiy/nba_data](https://github.com/shufinskiy/nba_data) (they
  come as `.tar.xz` archives; about 940 MB once unpacked), unpack them
  into `data/raw/` and knit. The free-throw dataset is then rebuilt from
  scratch, which takes from a few seconds to a minute, depending on the
  computer. To use a different folder, change `raw_folder` in the header
  (or knit with parameters).

Missing packages are installed automatically. Output tables are written
to `data/derived/` and figures to `figures/`.

``` r
raw_folder     <- params$raw_folder   # folder with the 10 nbastats_ CSV files
derived_folder <- "data/derived"      # derived tables (and the free_throws.csv.gz fallback)
figure_folder  <- "figures"
dir.create(derived_folder, showWarnings = FALSE, recursive = TRUE)
dir.create(figure_folder,  showWarnings = FALSE, recursive = TRUE)

raw_files     <- file.path(raw_folder, sprintf("nbastats_%d.csv", 2015:2024))
free_throw_gz <- file.path(derived_folder, "free_throws.csv.gz")
use_raw       <- all(file.exists(raw_files))
if (!use_raw && !file.exists(free_throw_gz)) {
  stop("Neither the raw files (", paste(basename(raw_files[!file.exists(raw_files)]), collapse = ", "),
       ") nor '", free_throw_gz, "' were found. See 'How to run this file' at the top.")
}

# Install any missing packages, then load them (R.utils lets data.table read .gz files)
pkgs <- c("data.table", "ggplot2", if (!use_raw) "R.utils")
for (pkg in pkgs) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg, repos = "https://cloud.r-project.org")
}
library(data.table)
library(ggplot2)
theme_set(theme_minimal(base_size = 12))
knitr::opts_chunk$set(message = FALSE, warning = FALSE, fig.width = 7, fig.height = 4.5,
                      fig.path = paste0(figure_folder, "/"))

# Helpers for numbers quoted in the text
num  <- function(x, digits = 2) sub("^-", "−", formatC(x, format = "f", digits = digits))
ci   <- function(lo, hi, digits = 2) sprintf("[%s, %s]", num(lo, digits), num(hi, digits))
pval <- function(p) if (p < 0.001) "p < 0.001" else paste("p =", formatC(signif(p, 2), format = "fg", digits = 2, flag = "#"))
big  <- function(n) format(n, big.mark = ",")
```

## Research question and hypotheses

**Question:** Do NBA players shoot free throws worse when the game is on
the line?

**Pressure** = a free throw in the 4th quarter or overtime with 60
seconds or less left on the clock and the score within 5 points before
the shot. Every other free throw is **normal**.

We answer two different questions, and they use different observational
units:

| Question | Unit | Hypotheses |
|----|----|----|
| Pooled: is the league-wide FT% different in pressure situations? | one free throw | H₀: p_pressure = p_normal vs. Hₐ: p_pressure ≠ p_normal |
| Within-player (primary): does the *same* player shoot worse under pressure? | one player | H₀: μ_d = 0 vs. Hₐ: μ_d ≠ 0, where d = pressure FT% − normal FT% (percentage points) |
| Ability: does the change depend on how good a shooter the player is? | one player | H₀: β₁ = 0 vs. Hₐ: β₁ ≠ 0 in d = β₀ + β₁·x + ε |

We treat the within-player paired t-test as our **primary** analysis.
Everything else is supporting or a robustness check.

## 1. Building the free-throw dataset

Data: NBA regular-season play-by-play, 2015-16 through 2024-25, from
[shufinskiy/nba_data](https://github.com/shufinskiy/nba_data). This
chunk pulls every free throw out of the play-by-play, so the whole
analysis can be rerun from the raw files. If the raw files are not
available, it reads the saved result instead.

``` r
# Pull every free throw out of one season of play-by-play
extract_free_throws <- function(year) {
  pbp <- fread(file.path(raw_folder, sprintf("nbastats_%d.csv", year)),
               select = c("GAME_ID", "EVENTNUM", "EVENTMSGTYPE", "PERIOD", "PCTIMESTRING",
                          "HOMEDESCRIPTION", "VISITORDESCRIPTION", "SCOREMARGIN", "PLAYER1_ID", "PLAYER1_NAME"),
               colClasses = list(character = c("GAME_ID", "SCOREMARGIN", "PCTIMESTRING")))

  # Regular-season games only (3rd digit of the 10-digit GAME_ID is 2)
  pbp[, GAME_ID := sprintf("%010.0f", as.numeric(GAME_ID))]
  pbp <- pbp[substr(GAME_ID, 3, 3) == "2"]
  setorder(pbp, GAME_ID, EVENTNUM)

  # Margin (home - away) is only listed when the score changes: carry it forward, then lag it to get the margin BEFORE each event
  pbp[, margin := suppressWarnings(as.numeric(ifelse(SCOREMARGIN == "TIE", "0", SCOREMARGIN)))]
  pbp[, margin := nafill(margin, type = "locf"), by = GAME_ID]
  pbp[is.na(margin), margin := 0]
  pbp[, margin_before := shift(margin, 1, fill = 0), by = GAME_ID]

  # Free throws only (event type 3), without technical and flagrant free throws
  ft <- pbp[EVENTMSGTYPE == 3]
  ft[, desc := paste(fcoalesce(HOMEDESCRIPTION, ""), fcoalesce(VISITORDESCRIPTION, ""))]
  ft <- ft[!grepl("Technical|Flagrant", desc, ignore.case = TRUE)]

  ft[, made := !grepl("MISS", desc)]
  ft[, seconds_left := as.numeric(sub(":.*", "", PCTIMESTRING)) * 60 + as.numeric(sub(".*:", "", PCTIMESTRING))]
  ft[, season := sprintf("%d-%02d", year, (year + 1) %% 100)]
  ft[, .(season, GAME_ID, PLAYER1_ID, PLAYER1_NAME, PERIOD, seconds_left, margin_before, made)]
}

if (use_raw) {
  free_throws <- rbindlist(lapply(2015:2024, extract_free_throws))
  cat("Free throws built from the raw play-by-play files.\n")
} else {
  free_throws <- fread(free_throw_gz, colClasses = list(character = "GAME_ID"))
  cat("Raw files not found: free throws read from", free_throw_gz, "\n")
}
```

    ## Free throws built from the raw play-by-play files.

``` r
# Pressure flag (main definition); reused with other cutoffs in the robustness checks
is_pressure <- function(ft, seconds = 60, margin = 5) {
  ft$PERIOD >= 4 & ft$seconds_left <= seconds & abs(ft$margin_before) <= margin
}
free_throws[, pressure := is_pressure(free_throws)]

# One name per player: the spelling he appears under most often
free_throws[, PLAYER1_NAME := names(which.max(table(PLAYER1_NAME))), by = PLAYER1_ID]

# Save the free-throw dataset (compressed) when it was rebuilt from the raw files
if (use_raw) fwrite(free_throws, free_throw_gz)
```

`margin_before` is the home team’s lead before the shot. Only its
absolute value matters for the pressure definition. No rows have missing
values:

``` r
colSums(is.na(free_throws))
```

    ##        season       GAME_ID    PLAYER1_ID  PLAYER1_NAME        PERIOD 
    ##             0             0             0             0             0 
    ##  seconds_left margin_before          made      pressure 
    ##             0             0             0             0

## 2. Pooled results (unit = one free throw)

``` r
pooled <- free_throws[, .(attempts = .N, made = sum(made), missed = sum(!made), FT_pct = round(100 * mean(made), 2)),
                      by = .(situation = fifelse(pressure, "pressure", "normal"))][order(situation)]
pooled
```

    ##    situation attempts   made missed FT_pct
    ##       <char>    <int>  <int>  <int>  <num>
    ## 1:    normal   505765 390322 115443  77.17
    ## 2:  pressure    17027  13329   3698  78.28

``` r
league_avg <- 100 * free_throws[pressure == FALSE, mean(made)]
fwrite(pooled, file.path(derived_folder, "pooled_ft_results.csv"))
```

``` r
# Pooled FT% bar chart (shown here and saved as a PNG)
draw_pooled_chart <- function() {
  bp <- barplot(pooled$FT_pct, names.arg = c("Normal", "Pressure"),
                col = c("#8A93A6", "#E8722A"), border = NA,
                ylim = c(0, 100), yaxt = "n", ylab = "Free-throw percentage",
                main = "Pooled FT%: normal vs. pressure")
  axis(2, at = seq(0, 100, 25), labels = paste0(seq(0, 100, 25), "%"), las = 1)
  text(bp, pooled$FT_pct + 5, sprintf("%.2f%%", pooled$FT_pct), font = 2)
}
draw_pooled_chart()
```

![](figures/pooled-chart-1.png)<!-- -->

``` r
png(file.path(figure_folder, "pooled_ft_bar_chart.png"), width = 1600, height = 1200, res = 200)
draw_pooled_chart()
invisible(dev.off())
```

Contingency table (all 522,792 free throws):

``` r
pooled_table <- table(Situation = ifelse(free_throws$pressure, "pressure", "normal"),
                      Result = ifelse(free_throws$made, "made", "missed"))
addmargins(pooled_table)
```

    ##           Result
    ## Situation    made missed    Sum
    ##   normal   390322 115443 505765
    ##   pressure  13329   3698  17027
    ##   Sum      403651 119141 522792

``` r
chisq.test(pooled_table)
```

    ## 
    ##  Pearson's Chi-squared test with Yates' continuity correction
    ## 
    ## data:  pooled_table
    ## X-squared = 11.409, df = 1, p-value = 0.000731

**Caution:** the chi-square test treats all 522,792 free throws as
independent. Shots by the same player, in the same game, or on the same
trip to the line are correlated, so this p-value overstates precision.
We report it only to describe the pooled pattern, not as our main
evidence.

### Pooled FT% by season

``` r
by_season <- free_throws[, .(attempts_normal   = sum(!pressure),
                             attempts_pressure = sum(pressure),
                             FT_pct_normal     = round(100 * mean(made[!pressure]), 2),
                             FT_pct_pressure   = round(100 * mean(made[pressure]), 2)),
                         by = season][order(season)]
by_season
```

    ##      season attempts_normal attempts_pressure FT_pct_normal FT_pct_pressure
    ##      <char>           <int>             <int>         <num>           <num>
    ##  1: 2015-16           53679              2110         75.43           79.38
    ##  2: 2016-17           53484              1757         77.07           77.69
    ##  3: 2017-18           49977              1889         76.56           77.50
    ##  4: 2018-19           53457              1675         76.51           76.42
    ##  5: 2019-20           45802              1531         77.18           77.86
    ##  6: 2020-21           44289              1507         77.51           80.36
    ##  7: 2021-22           50314              1636         77.34           78.30
    ##  8: 2022-23           54243              1819         78.11           77.68
    ##  9: 2023-24           50161              1523         78.28           79.71
    ## 10: 2024-25           50359              1580         77.90           78.10

``` r
fwrite(by_season, file.path(derived_folder, "results_by_season.csv"))
```

The pooled pressure FT% is higher than the normal FT% in 8 of 10
seasons, so the pooled pattern is not driven by one unusual season.

### Why does the pooled FT% go *up* under pressure?

Pressure free throws are not a random sample of shooters: teams get the
ball to (and foul) different players late in close games. If every
pressure free throw had been taken at the shooter’s own **normal** FT%,
the pooled pressure FT% would be:

``` r
player_normal <- free_throws[pressure == FALSE, .(own_normal_pct = mean(made)), by = PLAYER1_ID]
pressure_shots <- merge(free_throws[pressure == TRUE], player_normal, by = "PLAYER1_ID")

composition <- data.table(
  pressure_FTs_used       = nrow(pressure_shots),
  expected_if_no_pressure = round(100 * mean(pressure_shots$own_normal_pct), 2),
  actual_pressure_pct     = round(100 * mean(pressure_shots$made), 2)
)
composition
```

    ##    pressure_FTs_used expected_if_no_pressure actual_pressure_pct
    ##                <int>                   <num>               <num>
    ## 1:             17025                   80.08               78.28

So the shooters who take pressure free throws are better than average,
which pushes the pooled pressure % up. Compared to what *those same
shooters* normally make, they shoot worse. That is why the within-player
comparison is our primary analysis.

## 3. Forming the player sample (unit = one player)

To compare each player with himself, a player needs enough free throws
in both situations for his two percentages to be meaningful. We required
**at least 100 normal and at least 30 pressure free throws** over the 10
seasons (all seasons combined per player). Every qualifying player
counts **equally** in the player-level tests.

``` r
# One row per player: attempts and FT% in each situation
make_players <- function(ft, min_normal = 100, min_pressure = 30) {
  league <- 100 * ft[pressure == FALSE, mean(made)]
  p <- ft[, .(normal_attempts   = sum(!pressure),
              pressure_attempts = sum(pressure),
              normal_pct        = 100 * sum(made & !pressure) / sum(!pressure),
              pressure_pct      = 100 * sum(made & pressure)  / sum(pressure)),
          by = .(PLAYER1_ID, PLAYER1_NAME)]
  p <- p[normal_attempts >= min_normal & pressure_attempts >= min_pressure]
  p[, difference      := pressure_pct - normal_pct]
  p[, centered_normal := normal_pct - league]
  p[]
}

players <- make_players(free_throws)
cuts <- quantile(players$normal_pct, c(0, 1/3, 2/3, 1))
players[, ability_third := cut(normal_pct, cuts, labels = c("Lower", "Middle", "Upper"), include.lowest = TRUE)]
fwrite(players, file.path(derived_folder, "players.csv"))

cat("Ability-third cutoffs (normal FT%):", round(cuts[2:3], 1), "\n")
```

    ## Ability-third cutoffs (normal FT%): 78.8 84.3

Ability thirds split the 161 players into equal groups by normal FT%:
**Lower** below 78.8%, **Middle** 78.8–84.3%, **Upper** above 84.3%.

How we got from every free throw to the analysis sample:

``` r
all_players <- free_throws[, .(normal_attempts = sum(!pressure), pressure_attempts = sum(pressure)), by = PLAYER1_ID]

flow <- data.table(
  step = c("All free throws (players who shot any FT)",
           "Players with >= 1 pressure FT",
           "... and >= 100 normal FTs",
           "... and >= 30 pressure FTs (analysis sample)"),
  n_players = c(nrow(all_players),
              all_players[pressure_attempts >= 1, .N],
              all_players[pressure_attempts >= 1 & normal_attempts >= 100, .N],
              nrow(players))
)
flow[, n_free_throws := c(nrow(free_throws), NA, NA, sum(players$normal_attempts + players$pressure_attempts))]
flow
```

    ##                                            step n_players n_free_throws
    ##                                          <char>     <int>         <int>
    ## 1:    All free throws (players who shot any FT)      1358        522792
    ## 2:                Players with >= 1 pressure FT       716            NA
    ## 3:                    ... and >= 100 normal FTs       620            NA
    ## 4: ... and >= 30 pressure FTs (analysis sample)       161        284295

``` r
players[, .(players = .N, normal_FTs = sum(normal_attempts), pressure_FTs = sum(pressure_attempts))]
```

    ##    players normal_FTs pressure_FTs
    ##      <int>      <int>        <int>
    ## 1:     161     272262        12033

Players who were excluded took 238,497 free throws, but only 4,994 of
the 17,027 pressure free throws: most pressure shots come from players
in our sample.

### Sample distributions

``` r
ggplot(players, aes(pressure_attempts)) +
  geom_histogram(binwidth = 10, boundary = 30, fill = "grey60", color = "white") +
  labs(x = "Pressure free throws per player", y = "Players",
       title = paste0("Pressure attempts (", nrow(players), " players)"))
```

![](figures/distributions-1.png)<!-- -->

``` r
ggplot(players, aes(normal_pct)) +
  geom_histogram(binwidth = 2, fill = "grey60", color = "white") +
  geom_vline(xintercept = league_avg, linetype = "dashed") +
  labs(x = "Normal FT% (dashed = league average)", y = "Players", title = "Normal FT%")
```

![](figures/distributions-2.png)<!-- -->

``` r
ggplot(players, aes(difference)) +
  geom_histogram(binwidth = 2, boundary = 0, fill = "grey60", color = "white") +
  geom_vline(xintercept = 0) +
  geom_vline(xintercept = mean(players$difference), linetype = "dashed") +
  labs(x = "Pressure FT% − normal FT% (percentage points)", y = "Players", title = "Within-player change")
```

![](figures/distributions-3.png)<!-- -->

``` r
players[, .(n = .N, mean = mean(difference), sd = sd(difference), median = median(difference),
            min = min(difference), max = max(difference), players_worse = sum(difference < 0))][, lapply(.SD, round, 2)]
```

    ##        n  mean    sd median    min   max players_worse
    ##    <num> <num> <num>  <num>  <num> <num>         <num>
    ## 1:   161 -1.14  6.16  -1.33 -15.15 17.08            89

## 4. Paired t-test (primary analysis)

H₀: μ_d = 0 vs. Hₐ: μ_d ≠ 0, where d = pressure FT% − normal FT% for
each player (percentage points), n = 161 players, df = 160.

``` r
paired <- t.test(players$pressure_pct, players$normal_pct, paired = TRUE)
paired
```

    ## 
    ##  Paired t-test
    ## 
    ## data:  players$pressure_pct and players$normal_pct
    ## t = -2.3561, df = 160, p-value = 0.01968
    ## alternative hypothesis: true mean difference is not equal to 0
    ## 95 percent confidence interval:
    ##  -2.1029707 -0.1851004
    ## sample estimates:
    ## mean difference 
    ##       -1.144036

**Assumptions**

- *Independence:* each player contributes one difference, and different
  players’ differences are treated as independent. (A player’s own free
  throws are not independent of each other, but they are summarized into
  one number per player.)
- *Normality:* the differences are roughly symmetric (histogram above,
  Q-Q plot below), and with n = 161 the CLT makes the t-test reliable.
- *Noise:* a pressure FT% from as few as 31 attempts is noisy (that is
  why SD ≈ 6.2 points), but noise in d widens the CI; it does not bias
  the mean.

``` r
ggplot(players, aes(sample = difference)) + stat_qq() + stat_qq_line() +
  labs(title = "Q-Q plot of player differences", x = "Theoretical quantiles", y = "Sample quantiles")
```

![](figures/qq-1.png)<!-- -->

**Weighting check.** The t-test weights every player equally. Weighting
by attempts instead (pooling all 161 players’ shots) gives:

``` r
players[, .(player_weighted_change   = round(mean(difference), 2),
            attempt_weighted_change  = round(weighted.mean(difference, pressure_attempts), 2))]
```

    ##    player_weighted_change attempt_weighted_change
    ##                     <num>                   <num>
    ## 1:                  -1.14                   -1.57

``` r
# Pooling all shots of the analysis sample ignores who took them
free_throws[PLAYER1_ID %in% players$PLAYER1_ID, .(attempts = .N, FT_pct = round(100 * mean(made), 2)), by = pressure]
```

    ##    pressure attempts FT_pct
    ##      <lgcl>    <int>  <num>
    ## 1:    FALSE   272262  80.22
    ## 2:     TRUE    12033  80.19

Pooling the 161 players’ shots makes normal and pressure FT% look almost
equal, because the players with the most pressure attempts are the best
shooters. The paired test avoids this by comparing each player only with
himself.

**Interpretation:** among these 161 players, free-throw percentage was
on average about 1.1 percentage points lower in pressure situations than
in normal situations (95% CI from about −2.1 to −0.2). This is a small
average decrease, not evidence that every player shoots worse: 72 of 161
players actually shot the same or better.

## 5. Change by ability group (unit = one player)

Players are split into thirds by normal FT%. For each third we test H₀:
μ_d = 0 with a one-sample t-test on the players’ differences, then use a
Bonferroni adjustment (× 3) because we run three tests. A one-way ANOVA
tests whether the mean change differs between thirds at all.

``` r
# Summary and one-sample t-test for a group of players
summarise_group <- function(d) {
  tt <- t.test(d$difference)
  data.table(players = nrow(d), normal_FTs = sum(d$normal_attempts), pressure_FTs = sum(d$pressure_attempts),
             avg_normal_pct = mean(d$normal_pct), mean_change = mean(d$difference), sd = sd(d$difference),
             ci_low = tt$conf.int[1], ci_high = tt$conf.int[2], t = unname(tt$statistic), p = tt$p.value)
}

# One row per third (Bonferroni-adjusted), plus an "All" row (the paired t-test, unadjusted)
by_third <- players[, summarise_group(.SD), by = ability_third][order(ability_third)]
by_third[, p_bonferroni := pmin(1, 3 * p)]
ability_table <- rbind(by_third[, ability_third := as.character(ability_third)],
                       cbind(ability_third = paste("All", nrow(players)), summarise_group(players), p_bonferroni = NA))
ability_table[, lapply(.SD, function(x) if (is.numeric(x)) round(x, 3) else x)]
```

    ##    ability_third players normal_FTs pressure_FTs avg_normal_pct mean_change
    ##           <char>   <num>      <num>        <num>          <num>       <num>
    ## 1:         Lower      54      95644         3262         73.188       0.170
    ## 2:        Middle      53      86071         3779         81.520      -1.617
    ## 3:         Upper      54      90547         4992         86.897      -1.993
    ## 4:       All 161     161     272262        12033         80.529      -1.144
    ##       sd ci_low ci_high      t     p p_bonferroni
    ##    <num>  <num>   <num>  <num> <num>        <num>
    ## 1: 6.700 -1.659   1.998  0.186 0.853        1.000
    ## 2: 6.475 -3.402   0.168 -1.818 0.075        0.224
    ## 3: 5.084 -3.381  -0.606 -2.881 0.006        0.017
    ## 4: 6.161 -2.103  -0.185 -2.356 0.020           NA

``` r
fwrite(ability_table, file.path(derived_folder, "players_by_ability_third.csv"))

anova_fit <- summary(aov(difference ~ ability_third, data = players))
anova_fit
```

    ##                Df Sum Sq Mean Sq F value Pr(>F)
    ## ability_third   2    144   72.01   1.919   0.15
    ## Residuals     158   5929   37.53

``` r
anova_p <- anova_fit[[1]][["Pr(>F)"]][1]
```

For transparency, here are the exact attempt counts behind each third
(made / attempts). We do **not** run attempt-level chi-square tests on
these, because attempts within a player are not independent.

``` r
ft_sample <- merge(free_throws, players[, .(PLAYER1_ID, ability_third)], by = "PLAYER1_ID")
dcast(ft_sample[, .(cell = sprintf("%d / %d (%.2f%%)", sum(made), .N, 100 * mean(made))),
                by = .(ability_third, situation = fifelse(pressure, "pressure", "normal"))],
      ability_third ~ situation, value.var = "cell")
```

    ## Key: <ability_third>
    ##    ability_third                 normal             pressure
    ##           <fctr>                 <char>               <char>
    ## 1:         Lower 69172 / 95644 (72.32%) 2397 / 3262 (73.48%)
    ## 2:        Middle 70385 / 86071 (81.78%) 3018 / 3779 (79.86%)
    ## 3:         Upper 78862 / 90547 (87.10%) 4234 / 4992 (84.82%)

## 6. Linear regression: does ability predict the change?

**Model:** d_i = β₀ + β₁·x_i + ε_i, for i = 1, …, 161 players

- y = d_i = pressure FT% − normal FT% (percentage points)
- x_i = normal FT% − league average normal FT% (77.17%), in percentage
  points
- β₀ = expected change for a league-average shooter; β₁ = extra change
  per 1-point-better normal FT%
- H₀: β₁ = 0 vs. Hₐ: β₁ ≠ 0 (and H₀: β₀ = 0)

``` r
model_main <- lm(difference ~ centered_normal, data = players)
summary(model_main)
```

    ## 
    ## Call:
    ## lm(formula = difference ~ centered_normal, data = players)
    ## 
    ## Residuals:
    ##      Min       1Q   Median       3Q      Max 
    ## -13.8306  -3.9972  -0.0817   3.6263  17.7124 
    ## 
    ## Coefficients:
    ##                 Estimate Std. Error t value Pr(>|t|)  
    ## (Intercept)     -0.69678    0.54239  -1.285   0.2008  
    ## centered_normal -0.13333    0.07404  -1.801   0.0736 .
    ## ---
    ## Signif. codes:  0 '***' 0.001 '**' 0.01 '*' 0.05 '.' 0.1 ' ' 1
    ## 
    ## Residual standard error: 6.118 on 159 degrees of freedom
    ## Multiple R-squared:  0.01999,    Adjusted R-squared:  0.01383 
    ## F-statistic: 3.243 on 1 and 159 DF,  p-value: 0.07362

``` r
confint(model_main)
```

    ##                      2.5 %    97.5 %
    ## (Intercept)     -1.7680023 0.3744514
    ## centered_normal -0.2795515 0.0128920

``` r
reg    <- coef(summary(model_main))
reg_ci <- confint(model_main)
r2     <- summary(model_main)$r.squared
```

``` r
par(mfrow = c(1, 2))
plot(model_main, which = 1:2)
```

![](figures/diagnostics-1.png)<!-- -->

Residuals show no clear curve or funnel, and the Q-Q plot is close to a
line, so the linear model assumptions look reasonable. But R² ≈ 0.02:
ability explains very little of the variation in d, and the slope is not
significant at the 5% level (95% CI \[−0.28, 0.01\], p = 0.074).

Intercept: β₀ = −0.70 is the predicted change for a league-average
(77.17%) shooter. Its 95% CI \[−1.77, 0.37\] contains 0 (p = 0.20). Why
is the intercept −0.70 but the paired t-test −1.14? The intercept is for
a 77.17% shooter, but our 161 players average about 80.5% (x ≈ +3.4).
Plugging that in gives −0.70 + (−0.13) × 3.4 ≈ −1.14: same model,
different player.

### Mathematical coupling / regression to the mean

Normal FT% appears in **both** x and y (y = pressure% − normal%). Any
random luck in a player’s normal FT% raises x and lowers y at the same
time, which creates a negative slope even if pressure has no effect. To
remove this, we split each player’s normal free throws into two halves
(alternating shots): **half A** measures ability (x) and **half B** is
the baseline for the change (y). Now the luck in x and y comes from
different shots.

``` r
ft_normal <- free_throws[pressure == FALSE & PLAYER1_ID %in% players$PLAYER1_ID]
ft_normal[, half := fifelse(seq_len(.N) %% 2 == 1, "A", "B"), by = PLAYER1_ID]

split <- dcast(ft_normal[, .(pct = 100 * mean(made)), by = .(PLAYER1_ID, half)], PLAYER1_ID ~ half, value.var = "pct")
split <- merge(split, players[, .(PLAYER1_ID, pressure_pct)], by = "PLAYER1_ID")
split[, `:=`(x_ability = A - league_avg, y_change = pressure_pct - B)]

model_split <- lm(y_change ~ x_ability, data = split)
cbind(estimate = coef(model_split), confint(model_split), p = coef(summary(model_split))[, 4])
```

    ##               estimate      2.5 %     97.5 %         p
    ## (Intercept) -0.8076150 -1.8757939 0.26056385 0.1373587
    ## x_ability   -0.1016341 -0.2444463 0.04117801 0.1618142

``` r
split_slope <- coef(model_split)[2]
split_p     <- coef(summary(model_split))[2, 4]
```

With coupling removed the slope goes from −0.13 (p = 0.074) to −0.10 (p
= 0.16). We conclude there is **no reliable evidence** that a player’s
ability predicts how much he drops under pressure.

## 7. Robustness checks

Each row rebuilds the player sample with a different choice and reruns
the paired t-test. This answers two questions: would the result change
with a different attempt threshold, or with a different pressure
definition?

``` r
paired_row <- function(label, ft, min_pressure = 30) {
  p  <- make_players(ft, min_pressure = min_pressure)
  tt <- t.test(p$difference)
  data.table(check = label, players = nrow(p), pressure_FTs = sum(p$pressure_attempts),
             mean_change = round(mean(p$difference), 2),
             ci = sprintf("[%.2f, %.2f]", tt$conf.int[1], tt$conf.int[2]), p_value = signif(tt$p.value, 2))
}

relabel <- function(seconds, margin) copy(free_throws)[, pressure := is_pressure(.SD, seconds, margin)]

robust <- rbind(
  paired_row("Main: 60 s, within 5, >= 30 pressure FTs", free_throws),
  paired_row("Min 20 pressure FTs", free_throws, 20),
  paired_row("Min 40 pressure FTs", free_throws, 40),
  paired_row("Min 50 pressure FTs", free_throws, 50),
  paired_row("Pressure = last 2 min, within 5", relabel(120, 5)),
  paired_row("Pressure = last 60 s, within 3", relabel(60, 3)),
  paired_row("Pressure = last 2 min, within 3", relabel(120, 3), 20),
  paired_row("No COVID seasons (2019-20, 2020-21)", free_throws[!season %in% c("2019-20", "2020-21")])
)
robust
```

    ##                                       check players pressure_FTs mean_change
    ##                                      <char>   <int>        <int>       <num>
    ## 1: Main: 60 s, within 5, >= 30 pressure FTs     161        12033       -1.14
    ## 2:                      Min 20 pressure FTs     239        13952       -1.31
    ## 3:                      Min 40 pressure FTs     126        10805       -1.56
    ## 4:                      Min 50 pressure FTs      98         9565       -1.97
    ## 5:          Pressure = last 2 min, within 5     212        17303       -1.15
    ## 6:           Pressure = last 60 s, within 3      97         5834       -1.74
    ## 7:          Pressure = last 2 min, within 3     202        10521       -1.91
    ## 8:      No COVID seasons (2019-20, 2020-21)     138         9173       -1.20
    ##                ci p_value
    ##            <char>   <num>
    ## 1: [-2.10, -0.19] 0.02000
    ## 2: [-2.22, -0.41] 0.00470
    ## 3: [-2.54, -0.58] 0.00200
    ## 4: [-3.04, -0.89] 0.00045
    ## 5: [-1.91, -0.38] 0.00340
    ## 6: [-3.06, -0.43] 0.01000
    ## 7: [-2.91, -0.91] 0.00022
    ## 8: [-2.22, -0.18] 0.02100

(The “last 2 min, within 3” row uses a 20-attempt minimum because the
narrower window leaves fewer players with 30 pressure shots.)

In 8 of 8 versions the average change is a significant drop at the 5%
level, ranging from 1.1 to 2.0 points (largest p-value 0.021).

## 8. Summary

| Analysis | Unit | Result |
|----|----|----|
| Pooled FT% | free throw | Pressure FT% is *higher* (78.28% vs 77.17%), because better shooters take more pressure FTs (expected 80.08% at their own normal rates); the chi-square p-value overstates precision |
| Paired t-test (primary) | player | Average change of −1.14 points, 95% CI \[−2.10, −0.19\], t = −2.36, df = 160, p = 0.020 |
| Ability thirds | player | Bonferroni-adjusted p: lower p = 1.0, middle p = 0.22, upper p = 0.017; ANOVA across thirds p = 0.15 |
| Regression | player | Intercept −0.70, 95% CI \[−1.77, 0.37\], p = 0.20; slope −0.13, 95% CI \[−0.28, 0.01\], p = 0.074, R² = 0.02; after removing coupling, slope −0.10 (p = 0.16) |
| Robustness | player | 8 of 8 versions give a significant drop, of 1.1 to 2.0 points |

## Session info

``` r
sessionInfo()
```

    ## R version 4.6.1 (2026-06-24)
    ## Platform: aarch64-apple-darwin23
    ## Running under: macOS Tahoe 26.7.3
    ## 
    ## Matrix products: default
    ## BLAS:   /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRblas.0.dylib 
    ## LAPACK: /Library/Frameworks/R.framework/Versions/4.6/Resources/lib/libRlapack.dylib;  LAPACK version 3.12.1
    ## 
    ## locale:
    ## [1] C.UTF-8/UTF-8/C.UTF-8/C/C.UTF-8/C.UTF-8
    ## 
    ## time zone: Europe/Berlin
    ## tzcode source: internal
    ## 
    ## attached base packages:
    ## [1] stats     graphics  grDevices utils     datasets  methods   base     
    ## 
    ## other attached packages:
    ## [1] ggplot2_4.0.3       data.table_1.18.6.1
    ## 
    ## loaded via a namespace (and not attached):
    ##  [1] vctrs_0.7.3        cli_3.6.6          knitr_1.51         rlang_1.3.0       
    ##  [5] xfun_0.60          otel_0.2.0         generics_0.1.4     S7_0.2.2          
    ##  [9] jsonlite_2.0.0     labeling_0.4.3     glue_1.8.1         htmltools_0.5.9   
    ## [13] sass_0.4.10        scales_1.4.0       rmarkdown_2.31     grid_4.6.1        
    ## [17] tibble_3.3.1       evaluate_1.0.5     jquerylib_0.1.4    fastmap_1.2.0     
    ## [21] yaml_2.3.12        lifecycle_1.0.5    compiler_4.6.1     dplyr_1.2.1       
    ## [25] RColorBrewer_1.1-3 pkgconfig_2.0.3    farver_2.1.2       digest_0.6.39     
    ## [29] R6_2.6.1           tidyselect_1.2.1   pillar_1.11.1      magrittr_2.0.5    
    ## [33] bslib_0.12.0       withr_3.0.3        tools_4.6.1        gtable_0.3.6      
    ## [37] cachem_1.1.0
