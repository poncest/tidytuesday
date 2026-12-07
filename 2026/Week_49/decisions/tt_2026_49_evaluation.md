# TT 2026 W49 — evaluation (tables only)

## Enrichment gate for candidate B (declared 2026-12-07 13:45 ET, before any further results)

| Gate | Requirement | Verdict | Evidence pointer |
|---|---|---|---|
| G1 Provenance | Intake, save rate and gap all from Best Friends 2025 reporting | FAIL for states (NY, FL intake Wagopedia-only; GA derived; TX, CA none); PASS national | decision record s3 |
| G2 Population | All three measures cover the same shelter population | not reached | s3 |
| G3 Denominator (HARD) | Gross vs net intake convention established for each figure used | FAIL: shelter gap uses 'Live Intakes', aggregate rate uses 'Net Intake'; neither term defined | s3 |
| G4 Period | Reporting windows compatible | not reached (dashboard Jun 2025-May 2026 vs report CY 2025) | s3 |
| G5 Robustness | Ratio survives published rounding and qualifiers (bounds, not points) | not reached | s3 |
| G6 Originality | Quantified result goes beyond Wagopedia's stated mechanism | not reached | s3 |
| G7 Coverage | States shown as examples, never a national sample | not reached | s3 |

Scope: national figure + the five states with published save rates (TX, CA, NY, FL, GA), primary Best Friends releases and documentation only. Directly published intake kept separate from back-calculated intake. No imputation, population proxies, dashboard scraping or data requests. G3 fails -> candidate B killed on method; task redefined to explanation (C) on the TT file.

## Candidate disposition (2026-12-07, after the gate)

| Candidate | Verdict | Criterion | Evidence pointer |
|---|---|---|---|
| B gap vs shortfall implied by the average rate | KILLED | G3 (hard) and G1 for states, as declared | gate table above |
| C what the no-kill gap measures | LIVE, task redefined to explanation; fresh criteria to declare | TT file + Best Friends definitions | decision record s1-s2 |
| D concentration | DEMOTED to context | already published by Wagopedia | Phase 0 check 4 |
| A burden vs relative performance | HOLD -> dropped | needs state intake (same G1 failure) | gate table above |

## Post-gate corrections (2026-12-07 13:55 ET)

| Item | Verdict | Criterion | Evidence pointer |
|---|---|---|---|
| C-variant "396k vs 829k non-live" | KILLED | periods differ (CY2025 report vs Jun 2025-May 2026 dashboard); non-live includes lost in care; a disclosure is not comparability | Best Friends report + shelter-pet-data page |
| 2020 methodology (gross vs net intake, gap = sum of shelter gaps) | context only; B stays killed | 2025 convention unconfirmed; clamping unspecified; state intake still fails G1 | State of U.S. Animal Sheltering 2020, Research Methods |

## Task C (explanation) -- criteria declared before the sweep, pass/fail

| ID | Criterion | Pass condition |
|---|---|---|
| C1 | Comprehension | A reader can say the gap is additional saves needed, not total deaths |
| C2 | Evidence fidelity | Every empirical quantity on the image comes from compatible 2025 reporting (same period, same population) |
| C3 | Measurement fidelity | The 90% threshold is shown or stated as applying to each shelter, not a statewide average |
| C4 | Prompt fit | The TT state data carries part of the explanation (not decoration beside a definition) |
| C5 | Editorial value | The reader's understanding changes beyond the original top-10 ranking |
| C6 | Population fidelity | Zeros, the four <50 bounds and rounded values keep their meaning; ties are not split visually |
| C7 | Neutrality | Nothing implies a large-gap state has worse shelter performance |
| C8 | Visual necessity | The geometry shows something a written definition alone cannot |

## Misreading table (informs the sweep)

| Misreading | Fix |
|---|---|
| 396,000 = all shelter deaths | define the gap at the number |
| No-kill = no animal dies | state the 90% benchmark and its 10% allowance |
| Zero gap = zero euthanasia | label zero as every shelter at 90% or above |
| Texas has the worst shelters | absolute shortfall vs relative rate kept apart |
| A gap of 50 = exactly 50 | show "fewer than 50" |
| All estimates observed | disclose ~20% of shelters estimated |
| Every animal beyond the 10% was assessed savable | describe a statistical benchmark, not a clinical judgement |
| Adjacent ranks = different outcomes | 51 ranks, 38 distinct values: show ties |
| Statewide 89% = nearly no-kill | the threshold applies shelter by shelter |

## Step 3 -- mirror tally (printed from diary dates; SWD Dec from the MM W49 printed tally)

| Window | bars | table/ledger/matrix | units | dot/beeswarm | ternary |
|---|---|---|---|---|---|
| last 10 | 4 | 3 | 1 | 1 | 1 |
| last 4 | 1 | 2 | 0 | 0 | 1 |

No family 3x in the last 4 -> wild-card rule not triggered. Bars most available (4 of 10): they carry the burden of proof.

## Step 3 -- rejection gate

| Concept | Verdict | Reason (data/story) |
|---|---|---|
| U2 share of national gap / T2 treemap / T3 cumulative curve | REJECTED | concentration already published by Wagopedia (D, context) |
| U3 gap / implied shortfall ratio | REJECTED | candidate B under another name (G3, G1) |
| W3 rate-vs-gap scatter, 5 states | REJECTED as framing | n = 5 invites a fitted relationship; concept survives as F2's direct-labelled comparison |
| R3 formula diagram with one worked state | REJECTED | fails C4: TT data decorative |
| C-variant gap vs non-live outcomes | REJECTED | killed on C2 (periods) |

Finalists for the narrative test: F1 (S1+T1), F2 (S3+S4+R2), F3 (S2+U1+R1). Geometry not selected.

## Step 4.5 -- finding-selection rule (declared 2026-12-07 14:00 ET, before verdicts)

Order: (1) every headline beat is carried by 2025 Best Friends figures on the image (C2, C4 hard); (2) it corrects a row of the misreading table; (3) reader relevance. Geometry, simplicity and word counts play no part here (tie-break scope, Step 5).

| Finalist | (1) beats carried by data | (2) misreading corrected | Verdict | Evidence pointer |
|---|---|---|---|---|
| F1 unit field | yes (counts) | "396k = deaths" via label only; geometry reads as concentration (published) | REJECT at narrative test (C5, C8) | Phase 0 check 4 |
| F2b statewide average vs every shelter | NO: no published-rate state is at or above 90% (NY 89%, rounded); beat would be hypothetical only | "89% = nearly no-kill" | REJECT as headline; labelled-hypothetical text at most | TT save_rate column |
| F2a gap (count) vs rate (share), 5 states + 46 "rate not published" | yes: FL 20,000 at 85% vs GA 19,800 at 79.8%; CA 54,400 at >80% | "Texas/large gap = worst shelters" (C7) | LIVE (Steven to select) -- the point is in Wagopedia's prose ("a size story"); value is showing it | TT file |
| F3 full distribution, zeros/bounds/ties | yes | "zero = no deaths" by label; "adjacent ranks differ" (38 values / 51 ranks) | FALLBACK; C8 doubtful | TT file |

## C2 provenance check for F2a (collected sources only, 2026-12-07 14:10 ET)

| State | Rate source | Gap in the same Best Friends document? | C2 |
|---|---|---|---|
| Texas | release Apr 15, 2026 (77%) | yes, 78,800 (species parts sum to 78,600) | pass |
| Georgia | release May 14, 2026 (79.8%) | yes, 19,800 = rankings value | pass |
| Florida | Oct 2026 packet (85%), not accessible | no | unresolved |
| California | Nov 2026 release ("just over 80%"), not found | no | unresolved |
| New York | 2025 NY dataset (89%), not found | no | unresolved |

F2a CLOSED: its correcting contrasts (FL vs GA, CA vs GA) rest on unresolved pairs; the passing pair (TX vs GA) confirms the misreading rather than correcting it.

## Revised F3 -- narrative test (ranking precision)

| Item | Result | Evidence pointer |
|---|---|---|
| Tie groups | 8 groups, 21 of 51 states; 38 distinct gap values | decision record s2 |
| Order within ties | alphabetical in all 8 groups | decision record s2 |
| Kinds of tie | 0 (exact: every shelter at 90%+), <50 (shared bound, values may differ), 6 groups of equal rounded estimates | TT file + rankings release |
| Selection rule (1) data carries every beat | pass | TT file |
| Selection rule (2) misreading corrected | "adjacent ranks = different outcomes" | misreading table |
| Verdict | SELECTED by the declared rule (only direction passing (1)); Steven to confirm | -- |

## Step 5 -- cheap-render decision rule (frozen 2026-12-07 14:10 ET, before any render)

Finding (fixed): 51 entries, 38 distinct published gap values; 21 entries (20 states + DC) share a value with another entry; within each of the 8 shared groups the listed order is alphabetical. Three kinds of shared value: exact 0 (4), shared bound <50 (4), equal rounded estimates (6 groups, 13).

Candidates: G1 rank-slot -> value-position mapping; G2 value strip, shared groups stacked; G3 tie-bracketed ranked table.

Identical scaffolding: 10 x 9 in, 320 dpi, same title/subtitle/caption text, same fonts (DM Sans stand-in), same three-kind encoding (0 = ink fill, <50 = hollow dashed, equal rounded = accent #722F37, unique = grey #8C847C), all 51 entries named, one export method. Judged on the full-size PNG; 400 px = full PNG downscaled, diagnostic only.

| ID | Operational test on the full-size render (pass/fail) |
|---|---|
| C1 | gap defined in the shared subtitle -> scaffold (identical in all, cannot decide) |
| C2 | only TT-file values plotted -> scaffold |
| C3 | the 0 group carries "every shelter at 90% or above" at the mark |
| C4 | all 51 entries visible and legible by name |
| C5 | from the image alone a reader can name the members of the 9,700 group and see that their order is alphabetical |
| C6 | three kinds of shared value visibly distinct; tied entries share one position (no tie drawn as two different values) |
| C7 | no good/bad colour or ordering cue beyond the published order |
| C8 | with title and subtitle covered, the 51 -> 38 collapse is visible from the geometry |

Outcome regions:
- 2+ pass -> tie-break: fewest decoding elements (legend keys + explanatory labels beyond names and values). Within-finding only.
- 1 passes -> it wins.
- none pass -> split scaffold defects (fix once in all, re-render) from encoding failures (verdict stands); if the search ends, change the task with fresh criteria, never loosen these.
- A render missing an element this rule allows is completed before any verdict, logged by time.
- Any criterion added after renders are seen is post-hoc, logged by time, cannot decide a loss.
| G2 builder defects (letterbox, captured text colour, codes not names) | completed before verdict, 14:20 ET | rule: completion before verdict | cheap_render/out/g2_value_strip.png (v1 kept as g2_v1) |

## Step 5 -- verdicts (full-size PNGs, 14:25 ET)

| Criterion | G1 rank -> value | G2 value strip (v2) | G3 bracketed table |
|---|---|---|---|
| C1, C2 | scaffold | scaffold | scaffold |
| C3 | pass | pass (label spans 0 and <50 columns -- WARN) | pass |
| C4 | pass | pass | pass |
| C5 | pass | pass | pass |
| C6 | pass | pass | FAIL: tied entries in separate row positions |
| C7 | pass | pass | pass |
| C8 | pass | pass | FAIL: 38 not visible from geometry |
| Decoding elements | 7 (4 keys + 2 column heads + zero note) | 6 (4 keys + axis note + zero note) | -- |

Rule result: 2 pass -> tie-break -> G2 (6 vs 7).
Post-hoc observations (logged by time, cannot decide): G2 shows no rank numbers, so a rank-based headline ("rank 39 vs 40") is not carried; G2's stacks read as columns (height = entries per value, could be read as size of gap); bars family carries the burden of proof. Any choice other than G2 = editorial override, logged beside this result (W48 precedent).

## Editorial decision after Step 5 (Steven, 14:15 ET -- logged separately from the rule result)

| Decision | Choice | Reason | Evidence pointer |
|---|---|---|---|
| Geometry | none selected; G2 preserved as the rule's result, no G1 override | editorial: all three give equal weight to 51 entries; the surprise (8 of 8 groups alphabetical) is buried | renders cheap_render/out/ |
| Next | back to Step 4 + ask-the-board for 2-3 new compositions | finding unchanged; C1-C8 unchanged | -- |
| C4 "all 51 named" | kept; any concept dropping names must declare and justify a change BEFORE rendering | scaffold rule | -- |

## Round 2 cheap-render rule (frozen 2026-12-07 14:25 ET, before any render; Round 1 rule and G2 verdict unchanged)

Candidates: G4 prevalence-first (21 of 51 + rank strip -> eight groups listed -> index); G5 example-first (39 Oklahoma / 40 Tennessee -> eight groups with large initials tied to rank + name -> rank strip -> index). G6 dropped (board).
Identical between G4 and G5: 10 x 9 in, 320 dpi, title/subtitle/caption, fonts, kind encoding, the same rank strip (tied ranks touch, different values separated by a gap: 38 blocks over 51 equal rank cells) and the same index naming all 30 unique entries with rank and value.
Gates: C1-C8 as declared, pass/fail, full-size PNG. 400 px = downscaled full PNG, diagnostic only.

First-read inspection (title and subtitle covered; structured inspection by Claude, not reader testing). For each: direct from the body / needs copy or calculation.
| Q | Question | Expected |
|---|---|---|
| Q1 | What is unusual about the ranking? | different ranks share a published value |
| Q2 | What pattern appears within those groups? | alphabetical order |
| Q3 | Isolated or recurring? | all eight groups |
| Q4 | How prevalent? | 21 of 51 |
| Q5 | Are the three kinds distinguishable? | zero / bound / equal rounded differ |

Outcome regions:
- Both pass C1-C8 -> T1 more Q answered directly; tie -> T2 narrative hierarchy (the alphabetical groups read as primary, the 30 unique entries as quietest); tie -> T3 fewer decoding elements; tie -> both kept for Steven.
- One passes -> it wins.
- None pass -> scaffold defects fixed once in both and re-rendered; encoding failures stand; if none survive, Steven decides between Round 1's result and a task change. Criteria are not loosened.
- A missing allowed element is completed before verdict, logged by time; criteria added after renders are post-hoc and cannot decide.

## Round 2 verdicts (full-size PNGs, 14:35 ET)

| Gate / test | G4 prevalence-first | G5 example-first |
|---|---|---|
| C1-C8 | all pass | all pass |
| Q1 unusual | direct ("21 of 51 ... share a published gap") | direct (39 / 40, both 9,700) |
| Q2 alphabetical | needs searching (no cue in the body; panel head says "rank order") | direct (large initials, "read the initials") |
| Q3 recurring | needs searching (sharing recurs; alphabet not cued) | direct ("all eight shared groups") |
| Q4 prevalence | direct ("21 of 51") | needs calculation (21 not in the body) |
| Q5 three kinds | direct | direct |
| T1 direct answers | 3 | 4 |

Rule result: both pass -> T1 -> G5 (4 vs 3). T2, T3 not reached.
Scaffold WARN in both (cannot decide): the four <50 strip cells carry separate dashed outlines and read as four items.
Post-hoc notes for the build (logged by time, not deciding): G5 lacks "21 of 51" in the body (Q4) -- add to the strip label; Oklahoma and Tennessee appear twice (lead + panel; Kanso); "--" to be an en dash; bound cells -> one dashed outline. Mirror: G5 is a typographic grid (table family) -> table family 2 of the last 4 with TT48, not 3.

## Step 6 handoff (14:40 ET)

| Item | Record |
|---|---|
| Round 2 scope | G4 vs G5 compared two complete treatments (order + large initials + alphabet cue), not sequencing alone; no reopening |
| Headlines to compare in the hero (Big Shoulders) | H1 "Different ranks, alphabetical order"; H2 "The alphabet hidden in the shelter rankings" (check: "hidden" may imply concealment -- neutrality); copy unlocked until Step 7 |
| Build changes | drop "read the initials"; "21 of 51" into the strip label; single dashed outline for the <50 block; lead pair without repeating the panel; legible 30-entry index; en dashes |

## Post-lock correction (chart-eval, 14:50 ET; Steven approved)

| Item | Record | Evidence pointer |
|---|---|---|
| Finding from chart-eval | ranks 1-51 are Wagopedia's numbering; Best Friends' release lists states unnumbered, no-kill states named separately; within-tie order alphabetical in Best Friends' own list | rankings release, Apr 2, 2026 |
| Copy change | subtitle names Wagopedia's compilation; caption clause on rank numbering, smallest gap first | 2026_49.R titles block |
| Guards | required: "wagopedia's compilation", "wagopedia's numbering", "smallest gap first", "names the four no-kill states separately" | decision record s4 |
| Gates | Step 7.5 + chart-eval to rerun on the new saved PNG | -- |

## Post-lock correction 2 (reader test, 16:00 ET; Steven approved)

| Item | Record | Evidence pointer |
|---|---|---|
| Misreading found | an outside read took the alphabetical order as the chart's own sorting ("rank numbers jump around within a block"); ranks inside each group are consecutive | reader read, 2026-12-07 |
| Fix | group_note under the group heading: each group shown in its rank order, smallest gap first; the alphabetical order is already in the source list | 2026_49.R titles + plot |
| Guards | required: "shown in its rank order", "already in the source list" | decision record s4 |
| Base file | Steven's styled 2026_49.R (with session-info block) edited in place; no other changes | -- |
