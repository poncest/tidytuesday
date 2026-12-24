# Data sources and availability

The data used in this repository comes from third parties and follows its
original sources' terms. The license for my code and charts doesn't cover it.

The file below is not included here. This page says where the data comes from
and what depends on it.

## MiracleHunter pages (2026, week 48)

| | |
|---|---|
| File | `2026/Week_48/decisions/tt_2026_48_f01_scrape.rds` |
| Used in | `2026/Week_48/decisions/tt_2026_48_f01_dates.R`, a check of the dates in the TidyTuesday file |
| Source | [MiracleHunter](https://www.miraclehunter.com/), pages read on November 30, 2026 |
| Available | Not from this repository. The pages can be read on the MiracleHunter website |
| Limits | The file holds text written by MiracleHunter |

The [week 48 chart](https://stevenponce.netlify.app/data_visualizations/TidyTuesday/2026/tt_2026_48.html)
doesn't need this file: it uses the
[TidyTuesday data](https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-12-01).
The results of the date check are in
`2026/Week_48/decisions/tt_2026_48_dates_reconstructed.csv`. Without the saved
file, the script reads the pages again, so its results can differ if the
website has changed.
