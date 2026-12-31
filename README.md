
<!-- README.md is generated from README.Rmd. Please edit that file -->

# **cfbplotR** <a href='https://cfbplotR.sportsdataverse.org/'><img alt="cfbplotR hex logo" src='https://raw.githubusercontent.com/sportsdataverse/cfbplotR/main/man/figures/logo.png' align="right" width="25%" min-width="120px" /></a>

<!-- badges: start -->

[![R-universe](https://img.shields.io/badge/dynamic/json?style=for-the-badge&color=success&label=r-universe&prefix=v&query=%24.Version&url=https%3A%2F%2Fsportsdataverse.r-universe.dev%2Fapi%2Fpackages%2FcfbplotR)](https://sportsdataverse.r-universe.dev/cfbplotR)
[![Version-Number](https://img.shields.io/github/r-package/v/sportsdataverse/cfbplotR?label=cfbplotR&logo=R&style=for-the-badge)](https://github.com/sportsdataverse/cfbplotR/)
[![R-CMD-check](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfbplotR/R-CMD-check.yaml?branch=main&label=R-CMD-Check&logo=R&logoColor=white&style=for-the-badge)](https://github.com/sportsdataverse/cfbplotR/actions/workflows/R-CMD-check.yaml)
[![Codecov](https://img.shields.io/codecov/c/github/sportsdataverse/cfbplotR?logo=codecov&style=for-the-badge)](https://app.codecov.io/gh/sportsdataverse/cfbplotR)
[![pkgdown](https://img.shields.io/github/actions/workflow/status/sportsdataverse/cfbplotR/pkgdown.yaml?branch=main&label=pkgdown&logo=github&style=for-the-badge)](https://github.com/sportsdataverse/cfbplotR/actions/workflows/pkgdown.yaml)
[![Lifecycle: superseded](https://img.shields.io/badge/lifecycle-superseded-blue.svg?style=for-the-badge&logo=github)](https://lifecycle.r-lib.org/articles/stages.html#superseded)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg?style=for-the-badge)](https://github.com/sportsdataverse/cfbplotR/blob/main/LICENSE.md)
[![Contributors](https://img.shields.io/github/contributors/sportsdataverse/cfbplotR?style=for-the-badge)](https://github.com/sportsdataverse/cfbplotR/graphs/contributors)
[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/cfbplotR?style=for-the-badge&logo=github)](https://github.com/sportsdataverse/cfbplotR)
[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

<!-- badges: end -->

> **`cfbplotR` is superseded by [`sdvplotR`](https://sdvplotR.sportsdataverse.org/)**, which is
> [on CRAN](https://cran.r-project.org/package=sdvplotR) and does the same for college football and dozens of other leagues.
> Existing `cfbplotR` code keeps working and serious bugs still get fixed, but new features go to `sdvplotR`.
> [How to move your code](#moving-to-sdvplotr) takes a few minutes.

[**`cfbplotR`**](https://cfbplotR.sportsdataverse.org/) is an R package for plotting College Football (CFB) team logos, player headshots, wordmarks, and conference logos in [**`ggplot2`**](https://ggplot2.tidyverse.org/) graphics and [**`gt`**](https://gt.rstudio.com/) tables. It is built on the [**`ggpath`**](https://mrcaseb.github.io/ggpath/) package and follows the conventions established by [nflplotR](https://nflplotr.nflverse.com/) — porting that proven approach to college football.

Part of the [SportsDataverse](https://sportsdataverse.org/) family of R packages for sports analytics.

Data freshness and pipeline status for every SportsDataverse dataset: [sportsdataverse.org/status](https://sportsdataverse.org/status).

## **Installation**

You can install the latest build from [R-universe](https://sportsdataverse.r-universe.dev/cfbplotR) with:

``` r
install.packages("cfbplotR", repos = c("https://sportsdataverse.r-universe.dev", getOption("repos")))
```

You can install the development version of [**`cfbplotR`**](https://github.com/sportsdataverse/cfbplotR) from [GitHub](https://github.com/sportsdataverse/cfbplotR) with:

``` r
# using the pak package (recommended):
if (!requireNamespace('pak', quietly = TRUE)){
  install.packages('pak')
}
pak::pak("sportsdataverse/cfbplotR")
```

``` r
# or using the devtools package:
if (!requireNamespace('devtools', quietly = TRUE)){
  install.packages('devtools')
}
devtools::install_github(repo = "sportsdataverse/cfbplotR")
```

``` r
# or clone and install locally
git clone https://github.com/sportsdataverse/cfbplotR
cd cfbplotR
Rscript -e "pak::local_install()"  # or: Rscript -e "devtools::install()"
```

## **Moving to sdvplotR**

``` r
install.packages("sdvplotR")
```

The functions do the same jobs. Swap `cfb` for `sdv` in the name, add `league = "cfb"`, and name the other arguments, because `league`
is not in the same place in every function:

``` r
# cfbplotR
geom_cfb_logos(aes(team = team), width = 0.075)

# sdvplotR
geom_sdv_logos(aes(team = team), league = "cfb", width = 0.075)
```

| cfbplotR | sdvplotR |
|----|----|
| `geom_cfb_logos()`, `geom_cfb_wordmarks()`, `geom_cfb_headshots()` | `geom_sdv_logos()`, `geom_sdv_wordmarks()`, `geom_sdv_headshots()` |
| `element_cfb_logo()`, `element_cfb_wordmark()`, `element_cfb_headshot()` | `element_sdv_logo()`, `element_sdv_wordmark()`, `element_sdv_headshot()` |
| `scale_color_cfb()`, `scale_fill_cfb()` | `scale_color_sdv()`, `scale_fill_sdv()` |
| `scale_x_cfb()`, `scale_y_cfb()` and their `_headshots()` forms | `scale_x_sdv()`, `scale_y_sdv()` and their `_headshots()` forms |
| `theme_x_cfb()`, `theme_y_cfb()` | `theme_x_sdv()`, `theme_y_sdv()` (no `league`) |
| `gt_fmt_cfb_logo()`, `gt_fmt_cfb_wordmark()`, `gt_fmt_cfb_headshot()` | `gt_sdv_logos()`, `gt_sdv_wordmarks()`, `gt_sdv_headshots()` |
| `gt_cfb_cols_label(Georgia, Alabama)` | `gt_sdv_cols_label(columns = c(Georgia, Alabama), league = "cfb")` |
| `gt_merge_stack_team_color()` | the same name, with `league = "cfb"` |
| `cfb_team_tiers()`, `cfb_team_factor()` | `sdv_team_tiers()`, `sdv_team_factor()` |
| `clean_school_names()`, `clean_team_abbrs()` | `sdv_clean_names()`, with `league = "cfb"`; `school =` is now `x =` |
| `valid_team_names()` | `sdv_teams("cfb")$location`, with `division = "FBS"` for one division and `include_conferences = TRUE` for the conferences too |
| `add_athlete_id_col()` | `sdv_add_athlete_id()` |
| `ggpreview()` | `sdv_ggpreview()` |
| `ggtitle_image()`, `theme_title_image()` | the same names; `ggtitle_image()` takes `league = "cfb"` |
| `.cfbplotR_clear_cache()` | `sdv_clear_cache()`, which takes no arguments |
| `geom_from_path()`, `element_path()`, `geom_mean_lines()` and the other `ggpath` functions | the same names |

Two things to check:

- The school names of every FBS team work in both. About 270 other names that `cfbplotR` knows do not: short spellings of
  Division II and III schools (`"Angelo St."`), some conference names, and basketball schools without a football team, which are in
  `league = "mbb"`. `sdv_suggest()` proposes the name to use.
- `sdv_team_factor()` keeps each value as you wrote it and can order the levels differently. `cfb_team_factor()` cleans the
  names and sorts by them, so run `sdv_clean_names()` first if your data spells a team two ways.

## **Usage**

[You can follow the package tutorial for several detailed examples.](https://cfbplotR.sportsdataverse.org/articles/tutorial.html)

The core function `geom_cfb_logos()` adds CFB team logos to a ggplot. Axis helpers (`scale_x_cfb()`, `scale_y_cfb()`) replace axis labels with team logos via `element_cfb_logo()`. The `gt_fmt_cfb_logo()` helper adds logos inside `gt` table cells.

``` r
library(cfbplotR)
library(ggplot2)

# grab the first 32 valid team abbreviations
team <- valid_team_names()[1:32]
df <- data.frame(
  a     = rep(1:8, 4),
  b     = sort(rep(1:4, 8), decreasing = TRUE),
  teams = team
)

ggplot(df, aes(x = a, y = b)) +
  geom_cfb_logos(aes(team = teams), width = 0.075) +
  geom_label(aes(label = teams), nudge_y = -0.35, alpha = 0.5) +
  theme_void()
```

``` r
library(cfbplotR)
library(ggplot2)

# logos on the x-axis via scale_x_cfb() + element_cfb_logo()
df2 <- data.frame(
  team  = c("Alabama", "Georgia", "Ohio State", "Michigan"),
  score = c(42, 38, 35, 30)
)

ggplot(df2, aes(x = team, y = score)) +
  geom_col(aes(fill = team), show.legend = FALSE) +
  scale_x_cfb(labels = "logo") +
  theme_minimal() +
  theme(
    axis.text.x = element_cfb_logo(size = 1)
  )
```

``` r
library(cfbplotR)
library(gt)

# logos inside a gt table
data.frame(
  team  = c("Alabama", "Georgia", "Ohio State"),
  wins  = c(13, 12, 11)
) |>
  gt() |>
  gt_fmt_cfb_logo(columns = "team")
```

## **Documentation**

For more information on the package and function reference, please see
the [**`cfbplotR`** documentation website](https://cfbplotR.sportsdataverse.org).

- [Function reference](https://cfbplotR.sportsdataverse.org/reference/index.html)
- Vignette: [Using cfbplotR](https://cfbplotR.sportsdataverse.org/articles/tutorial.html)
- [NEWS / changelog](https://cfbplotR.sportsdataverse.org/news/index.html)

There is also a printable [**cheat sheet (PDF)**](https://sportsdataverse.org/cheatsheets/sdvplotR-cfb4th-cfbseedR.pdf) that maps each cfbplotR function to its **`sdvplotR`** replacement, one of [a set covering every SportsDataverse package](https://sportsdataverse.org/cheatsheets).

## **Companion packages**

- [**`cfbfastR`**](https://cfbfastR.sportsdataverse.org/) supplies the
  college football play-by-play, team and player data to plot.
- [**`sdvplotR`**](https://sdvplotR.sportsdataverse.org/) brings the same
  logo, color and table toolkit to dozens of leagues, college football included, and
  replaces this package.
- [**`ggpath`**](https://mrcaseb.github.io/ggpath/) is the image engine
  underneath, and [**`nflplotR`**](https://nflplotr.nflverse.com/) is the
  NFL counterpart whose conventions `cfbplotR` follows.

## **The SportsDataverse**

`cfbplotR` is part of the [**SportsDataverse**](https://sportsdataverse.org/), a family of open-source R, Python, and Node.js packages for sports data.

| Package | Sport / Scope |
|----|----|
| [**cfbfastR**](https://cfbfastR.sportsdataverse.org/) | College football |
| [**hoopR**](https://hoopR.sportsdataverse.org/) | Men’s basketball (NBA & NCAA) |
| [**wehoop**](https://wehoop.sportsdataverse.org/) | Women’s basketball (WNBA & NCAA) |
| [**fastRhockey**](https://fastRhockey.sportsdataverse.org/) | Hockey (NHL & PWHL) |
| [**baseballr**](https://billpetti.github.io/baseballr/) | Baseball (MLB, MiLB, NCAA) |
| [**oddsapiR**](https://oddsapiR.sportsdataverse.org/) | Sports betting odds (The Odds API) |
| [**sportsdataverse-R**](https://r.sportsdataverse.org/) | Umbrella R metapackage |
| [**sportsdataverse-py**](https://py.sportsdataverse.org/) · [**sportsdataverse.js**](https://js.sportsdataverse.org/) | Python & Node.js |

See the full ecosystem at [sportsdataverse.org](https://sportsdataverse.org/).

## **Follow the [SportsDataverse](https://x.com/SportsDataverse) on X and star this repo**

[![X Follow](https://img.shields.io/twitter/follow/SportsDataverse?color=blue&label=%40SportsDataverse&logo=x&style=for-the-badge)](https://x.com/SportsDataverse)

[![GitHub stars](https://img.shields.io/github/stars/sportsdataverse/cfbplotR.svg?color=eee&logo=github&style=for-the-badge&label=Star%20cfbplotR&maxAge=2592000)](https://github.com/sportsdataverse/cfbplotR)

<a href="https://github.com/sportsdataverse/cfbplotR">
<picture>
<source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/sportsdataverse/cfbplotR/star-history/star-history-dark.svg">
<img alt="Star history of sportsdataverse/cfbplotR" src="https://raw.githubusercontent.com/sportsdataverse/cfbplotR/star-history/star-history.png" width="600">
</picture>
</a>

## **Our Authors**

- [Jared Lee](https://github.com/Kazink36) </br>
  <a href="https://github.com/Kazink36" target="blank"><img src="https://img.shields.io/github/followers/Kazink36?color=eee&logo=Github&style=for-the-badge" alt="@Kazink36" /></a>

- [Saiem Gilani](https://x.com/saiemgilani) </br>
  <a href="https://x.com/saiemgilani" target="blank"><img src="https://img.shields.io/twitter/follow/saiemgilani?color=blue&label=%40saiemgilani&logo=x&style=for-the-badge" alt="@saiemgilani" /></a>
  <a href="https://github.com/saiemgilani" target="blank"><img src="https://img.shields.io/github/followers/saiemgilani?color=eee&logo=Github&style=for-the-badge" alt="@saiemgilani" /></a>

- [Sebastian Carl](https://x.com/mrcaseb) </br>
  <a href="https://x.com/mrcaseb" target="blank"><img src="https://img.shields.io/twitter/follow/mrcaseb?color=blue&label=%40mrcaseb&logo=x&style=for-the-badge" alt="@mrcaseb" /></a>
  <a href="https://github.com/mrcaseb" target="blank"><img src="https://img.shields.io/github/followers/mrcaseb?color=eee&logo=Github&style=for-the-badge" alt="@mrcaseb" /></a>

<!-- cheatsheet-section -->

## **Cheat sheet**

A printable reference for college football plots with **`sdvplotR`** (`league = "cfb"`), including a cfbplotR → sdvplotR function map, shared with **`cfb4th`** and **`cfbseedR`**.

📄 **[Download the sdvplotR / cfb4th / cfbseedR cheat sheet (PDF)](https://sportsdataverse.org/cheatsheets/sdvplotR-cfb4th-cfbseedR.pdf)**

**`sdvplotR`** also has its own sheet, for all of its leagues: **[Download the sdvplotR cheat sheet (PDF)](https://sportsdataverse.org/cheatsheets/sdvplotR.pdf)**.

Free to download, print and hand out; light and dark, US Letter landscape.
Every SportsDataverse package has one — browse them all at
**[sportsdataverse.org/cheatsheets](https://sportsdataverse.org/cheatsheets)**.

## **Code of Conduct**

Please note that the cfbplotR project is released with a [Contributor Code of Conduct](https://cfbplotR.sportsdataverse.org/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.

## **Citations**

To cite the [**`cfbplotR`**](https://cfbplotR.sportsdataverse.org/) R package in publications, use:

BibTeX Citation

``` bibtex
@misc{lee_carl_gilani_cfbplotR,
  author = {Lee, Jared and Gilani, Saiem and Carl, Sebastian},
  title = {cfbplotR: The SportsDataverse's R Package for College Football Plotting.},
  url = {https://cfbplotR.sportsdataverse.org},
  year = {2026}
}
```

## **License**

`cfbplotR` is released under the MIT License; see
[LICENSE.md](https://github.com/sportsdataverse/cfbplotR/blob/main/LICENSE.md).
