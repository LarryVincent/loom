# loom 0.0.0.9000

* Renamed from tartan to loom. Install with
  `remotes::install_github("LarryVincent/loom")` and load with `library(loom)`.
  The unmatched-label error class is now `loom_error_unmatched_label`.

## Import

* `qualtrics_auth()` registers Qualtrics credentials from `QUALTRICS_API_KEY`
  and `QUALTRICS_BASE_URL`.
* `fetch_qualtrics()` downloads a survey with its question list and column
  map, strips PII by default, and caches all three under `data/raw/`.
* `read_cached()` reloads a cached pull.
* `strip_pii()` and `pii_cols()` drop recipient names, email, IP address and
  location coordinates.
* `example_survey()` returns a synthetic, Qualtrics-shaped pull for examples
  and tests.

## Codebook

* `build_codebook()` creates a one-row-per-column codebook from a raw pull.
* `write_codebook()` and `read_codebook()` round-trip it through an editable
  CSV. `write_codebook()` will not overwrite an existing file unless asked.
* `apply_codebook()` renames columns and sets variable labels.

## Scales

* `scales_lib` is a library of 17 named response scales.
* `recode_scale()` converts text labels to labelled integers by exact match,
  and errors on any label that is not on the scale.
* `apply_scales()` recodes every column whose codebook `scale` is filled in.
* `as_scale_factor()` turns a labelled integer into an ordered factor.

## Cleaning

* `clean_completes()` drops display-order columns, keeps finished responses,
  drops previews, and adds `doi` and `loi`.
