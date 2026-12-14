# TT 2026 W50 — evaluation (tables only)

## Candidate C survival test (rule: tt_2026_50_matching_rule.md, declared before the join)

| Test | Result | Verdict | Evidence |
|---|---|---|---|
| Later > earlier at every cut (1952-2000), all matches | 7/7 cuts | pass | decision record s5 |
| Same, sole recipients | 7/7 | pass | s5 |
| Same, (a) drop winners already POTY | 7/7 | pass | s5 |
| Same, (b) first-time matches only | 7/7 | pass | s5 |
| Later-period election > non-election rate, every cut | 7/7 | pass | s5 |
| C survives | — | **survives** | — |

## Evidence Scorecard (re-run on computed values; criteria unchanged E1-E5)

| Candidate | E1 record level | E2 base rate | E3 not stated by source | E4 no repair | E5 reader prior | Evidence pointer |
|---|---|---|---|---|---|---|
| A counting rule | pass | pass (instrument = TT label) | pass (6 / 9 / 11 gap unstated) | pass | pass | s7 |
| C election years | pass | pass (non-election rate falls as election rate rises) | pass (presidents-at-least-once stated; timing not) | pass (enrichment, generator) | pass | s3-s6 |
| B groups | folded into A | — | — | — | — | Step 2 first pass |
| Age | killed E2 | — | — | — | — | Phase 0 |
| Runners-up | set aside E4 | — | — | — | — | Phase 0 |

No winner selected (Steven, 2026-12-14).

## Step 2 conditional-pass checks (2026-12-14, Steven's list)

| Check | Result | Verdict | Evidence |
|---|---|---|---|
| 1 Group exclusion explicit | indiv = 86 rows, asserted; used for match and annual recognition | pass | s3, s5 |
| 2 Assertions | unmatched lookup = {Coolidge, Hoover, Ford}; 1:1 / m:1 joins; 25 ledger rows, 14 matches, 2 shared; declared conditions stopifnot | pass | s2, s4, s7a |
| 3 Winner match vs broad recognition, election years | identical (0 differing years) | pass | s5a |
| 4 Rule scope | declared = one split (1976) + cut sweep of match rates; every-cut base rate logged POST-RESULT | logged | s7b |
| 5 Reverse denominator | share of recognition years that are election years: 0.364 -> 0.769 (base 0.25); after-share rises at every cut, 0.632 -> 1.0 | pass | s8 |
| 6 Endpoint 2024 vs 2026 | 1976-2024: 10/13 vs 3/36 (0.083); 2000-24: 7/7 vs 0/18; any-year share 0.265 | pass, unchanged direction | s9 |
| 7 Candidate A limitations | TIME 11 unreconciled (2 years unknown); women_groups is our hand rule | recorded | s11 |

## Selection (Steven, 2026-12-14 10:55)

| Decision | Choice | Note |
|---|---|---|
| Story | C primary | A kept in decision record s11; out of hero and caption |
| Primary claim | overall presidential recognition about as frequent; concentrated in election years | streak = supporting evidence |
| Banned | "identical"/"same" frequency, causes, media bias | |
| Unobserved cells | 1924-26, 2027 drawn structurally distinct from observed empty years | 26 cycle rows |
| Group selections | no separate encoding; exclusion disclosed | |

## Step 4.5 narrative test (copy only)

| Step | Text |
|---|---|
| Reader prior | Time puts the U.S. president on its Person of the Year cover more often than it used to |
| Corrected belief | About as often as before (11 of 49 years, 1927-75; 13 of 51, 1976-2026), but now almost only in election years (4 of 12 -> 10 of 13; other years 7 of 37 -> 3 of 38) |
| Question headline | Is Time naming more presidents? |
| Answer headline | Time still names a president about one year in four. Now it is the year they win |
| Geometry resolves tension? | Must show both era totals AND the move into election years in marks (gates C1, C2) |
| Verdict | Answer headline kept for all three renders |

## Step 5 cheap render rule (declared BEFORE any render, 2026-12-14)

Shared across renders: title, era-total and election-year labels (glue from data), caption, canvas 10 x 11 in, 320 dpi, DM Sans stand-in, palette (burgundy = president named in an election year; stone = president named in another year; outline = observed year, no president; dotted = outside the record). Streak declared REQUIRED evidence, drawn as marks in every render (W3 gets a 25-election sequence strip).

| Criterion | Pass/fail test (full-size PNG) |
|---|---|
| C1 invariant | Both era totals (11 of 49, 13 of 51) readable at the marks, and the similarity visible without arithmetic |
| C2 change | Concentration in election years visible in the marks, not only in text |
| C3 streak | The 7 consecutive election-year recognitions 2000-2024 identifiable as a run of marks |
| C4 population fidelity | All 100 observed years drawn; the 4 unobserved positions distinguishable from observed years without a president; nothing implies a zero for them |
| C5 denominators | Each era's observed-year count shown at the marks |
| C6 no overclaim | Geometry implies nothing the data lacks (a gap must not read as missing years; no implied trend line) |
| D1 400 px | DIAGNOSTIC only: full composition downscaled with magick::image_resize(); accent cluster still separable |

| Outcome | Rule |
|---|---|
| All C1-C6 pass for 1 render | It wins |
| 2+ pass | T1 fewest decoding elements (encodings + keys + annotation types), only between renders showing the same evidence; tie -> D1; tie -> Steven's call, logged |
| None pass | Scaffold defects fixed once across all and re-rendered; encoding failures stand; if search ends, change the task with fresh criteria |
| Incomplete render | Completed before any verdict, logged by timing |
| Judge | Claude reads each full-size PNG first; Steven confirms or overrides (override logged by timing, rule result kept) |

## Step 5 results (judged after renders, full size first; Claude's read, pending Steven)

Builder defects fixed once before any verdict (logged by timing, 2026-12-14): spanning "outside the record" label overlapped dotted cells (T1a, T1b) -> year label inside each dotted cell; T1b era header collided with column headers; W3 white patchwork spacer and a key naming a dotted state W3 never draws. Not changed: W3's letterbox on the shared 10 x 11 canvas (inherent to coord_equal at that canvas; affects D1 only).

| Criterion | T1a continuous | T1b era-separated | W3 twin waffles + strip |
|---|---|---|---|
| C1 invariant | pass (labels at era brackets) | pass (labels + era blocks) | pass (labels; equal-size blocks show similar fill density) |
| C2 change | pass (fill moves into election column) | pass | pass (dark/grey proportion shifts; position not used) |
| C3 streak | pass (7 filled election cells, bracket) | pass | pass (strip run, bracket) |
| C4 fidelity | pass (100 drawn; 4 dotted, labelled) | pass | pass (100 drawn; no unobserved drawn) |
| C5 denominators | pass | pass | pass |
| C6 overclaim | pass | pass (row labels continuous across the gap) | pass |
| Eligible | yes | yes | yes |
| T1 decoding elements | 7 | 8 | 8 |
| D1 400 px (diagnostic) | election-column cluster separable | separable; era headers legible | waffles small; colours separable |

T1 count (my enumeration): T1a = fill colour, dotted outline, column position, row order, key, era bracket, streak bracket. T1b = T1a + era headers. W3 = fill colour, reading order, panel split, election strip (second unit), key, era header text, streak bracket, strip title.
Same-evidence check: all three show the same evidence (era totals, election-year counts, streak) as marks plus identical labels; the tie-break applies.
Rule result: T1a (7 vs 8 vs 8). Not yet confirmed by Steven.

## Step 6 (2026-12-14): T1a confirmed by Steven as the rule result, no override

| Refinement | Done | Pointer |
|---|---|---|
| Era rates 22% vs 25% (same ink), exact counts + election denominators kept | yes | hero s5; guards s12 (rounding agreement) |
| Headline tested: "...about one year in four. / Since 2000, it has only happened in election years." | yes | guard: other years since 2000 = 0 of 20 |
| Streak + shared-selection disclosure kept | yes (caption lists the 4 shared years from data) | s12 |
| Dotted cells kept, internal labels removed (years moved to the key) | yes | subtitle |
| Observed empty cells lighter (#E6E2DA fill, no outline; 1.16:1 computed, structure only; filled marks vs it: stone 3.74, burgundy 7.47); dotted outline #8C847C 3.32:1 (was #958E84 2.92, fixed) | yes; fallback #C9C4BA | trade-off for Step 7 |
| Real faces (Big Shoulders 800, DM Sans, JetBrains Mono static instances) in the sandbox | yes | title 7.81 / 7.17 of 9.44 in (sandbox; Mac measure pending) |
| Hero delivered as 2026_50_hero.R; record hero_file points at it | yes | promote with the record line in the same step |

## Step 7 consolidated feedback (Steven, 2026-12-14 11:13): FIX FIRST, copy only

| Change | Done | Guard |
|---|---|---|
| Era block order: period, %, "of years had a president named", count, election count | yes | required "of years had a president named", both periods |
| Subtitle replaced with Steven's three lines (years from data) | yes | required "presidential election cycles", "outside the 1927-2026 record"; line widths 8.41/5.17/4.48 of 9.44 in (sandbox) |
| Caption shortened; shared names moved to the record (s12 print) | yes | banned: kissinger, andropov, starr, harris; required definitions, groups, rounding, UCSB |
| Mutation test: banned name in caption | guard failed as it should | s12 |
| Step 7.5 nine pass (Steven); Step 8: Technical Hygiene WARN pending Mac run | open | — |
| Mac run (2026-12-14 11:20): title 8.12/7.37, subtitle 8.38/5.17/4.47 of 9.44 in; PNG 3200 x 3680; "hero guards: all passed" | Technical Hygiene WARN -> PASS | s12 |
