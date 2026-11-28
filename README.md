# tartan

**A headless R toolkit for survey research.**

tartan takes a survey from raw platform export to analysis-ready data and tidy results. It pulls responses from Qualtrics, builds an editable codebook, recodes response scales, flags data-quality problems, and runs the analyses that come up on nearly every study: top-box scores, NPS, crosstabs and significance tests, driver models, segmentation.

It does not decide how anything looks. tartan is the model-and-controller layer of the workflow. Presentation lives in sibling projects: [Tweed](https://github.com/LarryVincent/tweed) for long-form HTML reports, [Twill](https://github.com/LarryVincent/twill) for revealjs decks, and a separate theme package for ggplot2 and tinytable styling.

> **Status: pre-alpha.** The package is being built in phases. Nothing below is on CRAN, and function names may change until v0.1.

## Why

Survey projects repeat themselves. The same steps get copied from one project folder to the next: download, rename columns, recode Likert labels to numbers, drop incompletes, compute top-2 box, crosstab by segment. Each copy drifts a little, and each fix lands in one project only. tartan is the one maintained copy.

## Principles

- **Headless.** No colors, fonts or table styles. Plot functions return unstyled ggplot objects that pick up whatever theme the caller sets.
- **The codebook is the source of truth.** One CSV, one row per column: original name, clean name, question text, item text, response scale. It's readable, editable and tracked in git.
- **Only the import layer knows the platform.** Everything after import works on a data frame plus a codebook. Supporting a new survey platform means writing a new import function, nothing more.
- **Fail loudly.** An unrecognized scale label or a missing column is an error, never a silent `NA`.
- **Compute, then draw.** Analysis functions return tidy tibbles; plotting and tables take those tibbles as input.

## Install

```r
# install.packages("remotes")
remotes::install_github("LarryVincent/tartan")
```

## Quick start

The API is in development. This is the intended shape of the phase 1 workflow:

```r
library(tartan)

qualtrics_auth()                      # reads QUALTRICS_API_KEY and QUALTRICS_BASE_URL

raw <- fetch_qualtrics("SV_xxxxxxxxxxxx") |>   # saves the raw pull to data/raw/
  clean_completes()                   # keep completes, drop display-order columns

build_codebook(raw) |>
  write_codebook("codebook.csv")      # fill in clean names and scales, then:

cb <- read_codebook("codebook.csv")

df <- raw |>
  apply_codebook(cb) |>               # rename columns, attach question text
  apply_scales(cb)                    # recode text labels to labelled integers

as_scale_factor(df$satisfaction)      # ordered factor, ready to plot
```

## Roadmap

| Phase | Scope |
| --- | --- |
| 1 | Package infrastructure; import (`fetch_qualtrics`, `read_cached`, `strip_pii`); codebook and recode (`build_codebook`, `apply_codebook`, `scales_lib`, `recode_scale`, `apply_scales`, `clean_completes`) |
| 2 | Data quality (`flag_quality`, screener terminations) and core analysis (`top_box`, `summarize_items`, `freq`, `nps`, `crosstab`, `compare_means`) |
| 3 | Unstyled plots (`plot_likert`, `plot_likert_stack`, `plot_freq`, `plot_nps`, `plot_completes`, `plot_means`) |
| 4 | Advanced analysis: driver models, reliability, factor analysis, segmentation, best-worst scaling, LLM-assisted open-end coding |

## Data and privacy

tartan never ships survey data. All examples and tests use a synthetic, Qualtrics-shaped fixture. By default, `fetch_qualtrics()` strips respondent names, email addresses, IP addresses and location coordinates at import. Keep API keys in `.Renviron` and out of version control.

## License

MIT © Larry Vincent
