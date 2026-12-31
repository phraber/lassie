# Regenerating R/sysdata.rda

`sysdata.R` sources the three scripts here and writes `R/sysdata.rda`, which
holds `CH505`, `aa.col` and `env.features`.

**`features.R` cannot be run as it stands.** It needs
`inst/extdata/Env_features.xls`, which is not in this repository, and reads it
with `gdata::read.xls`; `gdata` was archived from CRAN in 2023. So
`env.features` — the HIV-1 Env annotation that `plot.variant.frequency()` draws
when `annotate_env=TRUE` — can only be used as already committed in
`sysdata.rda`, not rebuilt.

To make it reproducible again: add the spreadsheet (or a CSV export of it) to
`inst/extdata`, and read it with `readxl::read_excel()` or `utils::read.csv()`
in place of `gdata::read.xls()`. The column and row selections in `features.R`
(`raw.features[11:866, c(9, 14:20, 25:26, 27:34, 37:39)]`) are specific to that
sheet's layout and would need checking against whatever is added.

`devtools::use_data()` is also deprecated; the current spelling is
`usethis::use_data()`.
