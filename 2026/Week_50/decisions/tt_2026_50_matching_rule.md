# TT 2026 W50 — Candidate C matching rule (declared before any join)

Declared 2026-12-14, before the election lookup was joined to clean_table.csv.

| Item | Rule |
|---|---|
| Elections | 25 US presidential elections, 1928-2024 (every 4 years). Winner = American Presidency Project (UCSB) mandates table |
| Terms | UCSB presidents list, term years "YYYY to YYYY" (Coolidge 1923-1929 from the same page; Trump 2nd term open-ended -> 2026) |
| Name normalization | Explicit alias table UCSB -> TT name; each alias must match exactly one TT name or the generator stops. No fuzzy matching |
| Match (election year) | A POTY row in year E whose name == the normalized winner of E |
| Group rows | Never match, even if a winner is among the people featured |
| Shared designations | A two-person row set counts as a match (flag shared = TRUE); excluded in the sole-recipient sensitivity |
| Incumbent / president-elect | Flag only: incumbent = winner's term covers E; otherwise president-elect. Both count as a match |
| Base rate unit | Calendar year Y, 1927-2026. "US presidential recognition" = some POTY row in Y names a person whose term years include Y, or the winner of an election held in Y |
| Base-rate comparison | Recognition rate in election years vs non-election years, same windows |
| Pre-declared cut points | 1952, 1960, 1968, 1976, 1984, 1992, 2000 (pattern must hold at every cut, not only the best one) |
| Repeat exclusion | (a) drop elections whose winner had already been POTY before E; (b) count only first-time POTY matches |
| Streak | Longest run of consecutive elections with a match; earlier runs printed for comparison |
| Survival test (stopping rule) | C survives only if: later-period match rate > earlier at EVERY cut; election-year rate > non-election-year rate in the later period; the pattern holds under both repeat exclusions and sole-recipient restriction. Any failure closes C |
| Out of scope | Parties, margins, media bias, causes |
