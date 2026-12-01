# TT 2026 W48 — Evaluation (decision tables only)

Supporting computations: `decisions/tt_2026_48_decision_record.R` (section 3). Narrative goes to the diary, not here.

## 1. Scorecard criteria — declared 2026-11-30, before any score

| ID | Criterion | Type | Pass / rating rule |
|---|---|---|---|
| S1 | Survives falsification, instrument base rate first | Gate | Every declared check holds; a claim true by construction is reported as construction, not as a finding |
| S2 | Effect a reader would feel | Gate | The difference is visible without a statistic (not a significant-but-flat result) |
| S3 | Novelty | Rating | Strong: stated by none of the TT readme, the source pages, the original chart, or the TT example image. Adequate: implied but not stated. Weak: already stated |
| S4 | Reader question | Rating | Strong: corrects a belief a reader of the readme or the original chart would hold. Adequate: interesting, no prior to correct. Weak: methodology only |
| S5 | Scope | Rating | Strong: the claim fits what the data measures in one sentence. Adequate: needs one disclosure. Weak: needs a methods paragraph |
| S6 | Reproducible on Steven's Mac | Gate | Every figure comes from section 3 output |

Rules (declared with the criteria):
- A failed gate kills the candidate.
- Survivors with at least two Strong among S3–S5 go to the sweep; the others become context or BTV material.
- No criterion scores visual potential or geometry.
- A+B integrated is kept only if all four hold: (i) both findings serve one corrected reader belief; (ii) removing either weakens it; (iii) it reads without a methods paragraph; (iv) it fits one composition. Otherwise the stronger standalone wins and the other goes to BTV.

## 2. Candidates

| ID | Candidate | Population | Claim under test |
|---|---|---|---|
| A | Misplaced centuries | 5 re-scraped MiracleHunter tables; fixed cohort | Date-extraction errors (day numbers and abbreviated centuries read as years) put hundreds of records from other periods in the 1st century |
| B | Two source populations | 1,479 Marian rows | The TT compilation holds traditionally approved claims before 1900 and unapproved claims from 1900; the source shows no pre-1900 unapproved list in its navigation |
| C | Beyond approved / rejected | 800 rows of MiracleHunter's "Unapproved Apparitions Since 1900" | Most recorded statuses are no decision, not rejection |
| A+B | Fixing the dates does not fix the comparison | A + B | The repaired chronology still cannot show an approval trend |

## 3. Falsification checks (section 3 of the decision record; Mac runs 2026-11-30)

| Check | Candidate | Test | Result | Verdict |
|---|---|---|---|---|
| B1 | B | Instrument identity: status text containing "approv" by source table | traditional 679 of 679; unapproved index 23 of 800 | PASS -- status is set by table membership (construction, not finding) |
| B2 | B | Repaired years crossing 1900 between tables | 0 (traditional 40-1899, n 659; unapproved 1900-2018, n 789) | PASS |
| B3 | B | 12 approved 20th-c. apparitions as approved Marian rows | 0 of 12 | PASS (text search) |
| B3b | B | Marian records matching those sites, repaired years + table (amended) | sandbox: 11 rows, all mentions (4 "following Beauraing" claims, Tilman Come 1933, 5 older "Fatima" titles, an Amsterdam "No decision" claim); none is the approved apparition | PASS (amended Mac run 2026-11-30; console to be pasted into the record) |
| B4 | B | Naive approval-wording share by century, one cohort, conventional centuries (amended; not an approval rate) | traditional rows ~100% approval wording in every century; unapproved index ~3% from 1900, on the same 1,454-row cohort | PASS (amended Mac run 2026-11-30; console to be pasted) |
| A1 | A | Fixed cohort (n 1,773), first-century rows before / after | 492 / 4 | PASS |
| A2 | A | Unresolved-left-unrepaired scenario (n 1,801) | 509 / 21 | PASS |
| A2b | A | Absolute upper bound: all 28 unresolved counted as 1st century | 32 | PASS |
| A3 | A | Last year of ranges / alternatives | 4 | PASS |
| A4 | A | TT century rule | 492 / 4 | PASS |
| C1 | C | Literal "No decision", no dictionary | 581 of 800 (72.6%) | PASS |
| C2 | C | Locked classes cover all rows | 800 of 800 | PASS |
| C3 | C | No decision: class 594 (74.25%, write "about three in four"); + uninvestigated 616 (77.0%). Recorded negative 123 (15.4%); + not established 140 (17.5%); + contradictory 143 (17.9%) | reproduced on Mac (amended run 2026-11-30) | PASS (no-decision finding holds under every variant) |

## 4. Scores (applied against the section 1 rules)

| Candidate | S1 | S2 | S3 | S4 | S5 | S6 | Decision |
|---|---|---|---|---|---|---|---|
| A | PASS | PASS | Strong | Strong | Strong | PASS | Advance to sweep |
| B | PASS | PASS | Strong | Strong | Strong | PASS | Advance to sweep |
| C | PASS | PASS | Adequate | Strong | Strong | PASS | Advance to sweep |
| A+B | Conditional | PASS | Strong | Strong | Adequate | PASS | Test in sweep; not promoted |

| Rating | Basis |
|---|---|
| A S3 Strong | No reviewed source states the misdated records; the original chart displays them |
| B S3 Strong | Not stated by the TT readme or the original chart; inferable only by comparing source page titles |
| C S3 Adequate | MiracleHunter's own page intro says the list includes uninvestigated and undetermined claims; the 3-in-4 share is not stated |
| A S4 / B S4 / C S4 Strong | Each corrects a belief the readme or the original chart invites (a 1st-century cluster; an approval trend; "96% rejection") |
| A+B S5 Adequate | Needs both mechanisms explained |

## 5. A+B integration conditions (declared in section 1)

| Condition | Status |
|---|---|
| (i) one corrected reader belief | PASS |
| (ii) removing either weakens it | Not shown -- B stands without A; A stands without B |
| (iii) reads without a methods paragraph | Conditional |
| (iv) fits one composition | Untested until the sweep |

## 6. Mirror tally (printed from archive entry headers, TT + MM, newest first)

| # | Shipped | Hero | Family |
|---|---|---|---|
| 1 | 2026-11-29 | MM W48 two-record ledger | ledger / table |
| 2 | 2026-11-23 | TT W47 mirrored reuse-class bars | bars |
| 3 | 2026-11-23 | MM W47 paired rate bars | bars |
| 4 | 2026-11-16 | MM W46 two-panel bars | bars |
| 5 | 2026-11-09 | TT W45 provenance split + paired ledger | ledger / table |
| 6 | 2026-11-09 | MM W45 three-panel unit grids | unit |
| 7 | 2026-11-02 | TT W44 two-panel beeswarm | dot strip |
| 8 | 2026-11-01 | MM W44 two-panel dot strip | dot strip |
| 9 | 2026-10-26 | TT W43 relative-price strips + count column | dot strip (+ bars partial) |
| 10 | 2026-10-26 | MM W43 standings table + team bars | ledger / table (+ bars partial) |

| Window | Bars | Ledger / table | Dot strip | Unit | Line / curve | Flow / slope | Negative space / map |
|---|---|---|---|---|---|---|---|
| Last 10 | 3 (+2 partial) | 3 | 3 | 1 | 0 | 0 | 0 |
| Last 4 | 3 | 1 | 0 | 0 | 0 | 0 | 0 |

Rule triggered (3 of last 4 = bars): the wild-card lens must put up a finalist that is genuinely tested; bars carry the burden of proof.

## 7. Concept sweep (5 lenses x 4) -- candidates A, B, C, A+B eligible independently

| ID | Lens | Candidate | Concept | Geometry family | Verdict |
|---|---|---|---|---|---|
| S1 | Story | B | "The cliff at 1900": naive approval-wording share by century, annotated as two lists meeting | line / step | Context or control |
| S2 | Story | A | 492 vs 4 first-century records, two bars | bars | KILL |
| S3 | Story | C | "Silence, not rejection": 800 unapproved-index records as a unit field by recorded status | unit | Finalist |
| S4 | Story | A+B | "Fixing the dates wasn't enough": published timeline, repaired timeline, cliff still there | two-panel line / strip | Finalist (integration test) |
| U1 | Comparison unit | B | Every Marian record as a dot on a repaired-year axis, colour = source list | dot strip | Merge into W2 |
| U2 | Comparison unit | B | Records per century, stacked by source list | bars | KILL |
| U3 | Comparison unit | B | Beauraing: one approved apparition absent, five related claims present | case panel | Supporting example only |
| U4 | Comparison unit | C | 113 status strings ranked by frequency | lollipop | KILL |
| T1 | Structure | B | 2x2 of approved / unapproved x before 1900 / from 1900: two filled cells, two empty ("not in this file" / "no list at source") | grid with negative space | Merge into W2 |
| T2 | Structure | A | Displacement: each of the 492 records drawn from its published century to its repaired century | slope / parallel axes | Finalist |
| T3 | Structure | A/B context | 1,990 rows split by how the status entered (scraped / assigned by page / not collected) | treemap / icicle | KILL as hero; caption fact |
| T4 | Structure | B | Mirrored timeline: traditional list above the axis, unapproved below, gap at 1900 | mirrored strip | Merge into W2 |
| R1 | Reader experience | A | Same axis, two panels: published vs repaired density of Marian records | two-panel density | Merge into S4 |
| R2 | Reader experience | C | The readme's "96%" set against what the 800 statuses say | annotated unit field | Merge into S3 |
| R3 | Reader experience | A+B | Three-step reveal: naive chart, dates repaired, the two lists | three-panel | Merge into S4 |
| R4 | Reader experience | B | "Find Beauraing": 1933 claims as dots, the approved apparition as a labelled absence | annotated dots | Supporting example only |
| W1 | Wild card | B | Two archive drawers with a 1900 divider | illustrative metaphor | KILL |
| W2 | Wild card | B | Two-thousand-year lanes: four lanes (approved / unapproved x in file / not in file); filled where the file has records, hatched where it has none | lanes with negative space (Ma) | Finalist (non-bar wild card) |
| W3 | Wild card | A | Arcs on one time axis from the 1st century to each record's repaired year | arc diagram | Merge into T2 |
| W4 | Wild card | C | Status "sediment": recorded statuses accumulating over time | stacked area | KILL |

## 8. Rejection gate (data or story reasons, structurally different families)

| ID | Family | Reason |
|---|---|---|
| U4 | lollipop | The unit is MiracleHunter's wording: 112 strings are near-singletons of phrasing, so the rank measures editing style, not rulings |
| W4 | stacked area | Needs decision dates; the file holds event years and only free-text dates for some rulings |
| U2 | stacked bars | Bar height mixes two admission rules, so it invites reading counts as how often apparitions happened (the record is not the world) |
| S2 | bars | The "before" 492 is an artifact count; a bar of equal standing invites reading it as 492 historical events |
| W1 | metaphor | Encodes no measured quantity beyond two counts |
| T3 | treemap | Corrects only the readme's per-category question; methods-only for a general reader (S4 Weak) |

## 9. Finalists for Step 4 (no geometry selected)

| Finalist | Candidate | Family | Why it is in | Main risk |
|---|---|---|---|---|
| T2 | A | slope / displacement | The movement itself explains the error | Lines can read as historical change, not correction |
| W2 | B | lanes with negative space (non-bar wild card) | Shows what the file holds and what it never collected, before / from 1900, on one time axis | Hatched "not in file" lanes must not read as zero events |
| S3 | C | unit field | Three in four "No decision" is visible at a glance | Unit family used in MM W45; colour must not cast all non-"no decision" as negative |
| S4 | A+B | two-panel timeline | Repair, then the cliff remains | Integration condition (ii) not shown; risk of a multi-panel audit |

| A+B condition | Status after sweep |
|---|---|
| (ii) removing either weakens it | Partly shown: B's timeline versions (W2, T4, U1) need A's repaired years -- with published years, 239 unapproved records sit in the 1st century and blur the boundary. B's 2x2 (T1) needs no dates at all |
| (iv) one composition | Testable at cheap render (S4 vs W2) |

## 10. Board outcome (Step 4)

| Finalist | Disposition | Basis |
|---|---|---|
| W2 | Tier 1, primary contender | Rebuilt as a categorical before-1900 / from-1900 x approved / unapproved 2x2; no proportional time axis |
| S3 | Tier 1, simplicity benchmark | Leads with the literal 581 of 800, independent of the dictionary |
| T2 | Tier 2, analytical challenger | Count-weighted paths, not 492 strands |
| S4 | Eliminated (BTV) | Integration condition (ii) fails: analytical dependency (B's timeline uses repaired years) is not narrative necessity |

## 11. Narrative test (Step 4.5) -- copy is provisional until the copy-lock step

| | W2 | S3 | T2 |
|---|---|---|---|
| Reader's prior (from the readme / original chart) | Modern Marian apparitions are approved far less often | An unapproved claim is a rejected claim ("rejection rate over 96%") | The file documents hundreds of 1st-century events |
| Corrected belief | Before 1900 the file holds only approved claims, from 1900 only unapproved ones; an approval rate across 1900 compares two different lists | About three in four of the claims MiracleHunter lists as unapproved have no recorded decision | Almost all 1st-century dates come from parsing errors; read again, 4 of 492 stay |
| Question headline | Did the Church become less likely to approve Marian apparitions? | What does "unapproved" mean? | Why are so many records dated to the 1st century? |
| Answer headline | The record changes at 1900, not necessarily the Church | Unapproved does not mean rejected | Hundreds of records were placed in the wrong century |
| Chosen for render | Answer (the matrix shows why) | Answer | Answer |
| Does the geometry resolve the tension? | Yes, if the empty cells read as "not collected" | Yes, if non-"No decision" marks don't read as rejection | Yes, if lines read as corrections, not events moving |

## 12. Cheap-render rule (frozen before any render)

| ID | Criterion (pass / fail; never weighted) |
|---|---|
| C1 | Immediate comprehension: the central finding is identifiable in about five seconds (Steven's first read decides) |
| C2 | Evidence fidelity: no implied historical incidence, approval probability, or verified supernatural determination |
| C3 | Visual necessity: the geometry adds understanding beyond the headline and two numbers |
| C4 | Editorial focus: one corrected reader belief dominates |
| C5 | Population clarity: denominator, exclusions and meaning of marks are identifiable on the image |
| C6 | Thumbnail diagnostic: the principal relationship survives at 400 px (judged after the full size) |
| M | Automatic failure: W2 empty cells read as zero events; S3 non-"No decision" marks read as rejected; T2 lines read as events moving through history |

| Outcome region | Rule |
|---|---|
| Two or more pass | Tie-break: fewest words on the image outside title, subtitle and caption needed to pass C1 and C5 (Kanso); if still tied, Steven's first read |
| One passes | It wins |
| None passes | Split defects: scaffold (fixed once across all renders, re-rendered) vs encoding (verdict stands). If encoding failures end the search, change the task and declare fresh criteria |
| W2 variant | W2a (counts in cells) vs W2b (unit marks in the filled cells, unapproved cell coloured by recorded status): W2b survives only if its marks pass C3 without failing C4 |

Scaffolding identical across renders: one script, 10 x 7 in, ragg at 320 dpi, same title / subtitle / caption sizes and margins, 400 px = the full PNG downscaled with magick::image_resize(). A verdict applies the criterion's words, not a sharper version.

## 13. Cheap-render log (Step 5)

| When | Render | Defect | Type | Action |
|---|---|---|---|---|
| sandbox render 1 | W2b | Bottom label clipped at the canvas edge and over the dashed cell | Scaffold | Fixed once (label split, grids resized), all re-rendered |
| sandbox render 1 | S3 | Lightest tier's label text unreadable on cream | Scaffold | Fixed once (ink labels, colour on a swatch), all re-rendered |
| sandbox render 2 | W2b | Label still clipped at right edge | Scaffold | Fixed (two lines), all re-rendered |
| -- | T2 | Not judged in the sandbox: needs the reconstructed dates on the Mac | -- | Render on the Mac with the same script |

Verdicts: pending Steven's first read of the full-size Mac set (C1), then C2-C6 and M on the saved files.

| When | Note | Status |
|---|---|---|
| after sandbox previews | W2b and S3 share the original chart's encoding (one square per record, colour by status); W2a does not | Observation only -- resemblance is not a declared criterion and cannot decide a loss |
| after sandbox previews | W2b: the status colouring adds a second belief ("no decision") inside the population story | Provisional C4 concern; marks may also fail C3 (no understanding beyond the two counts). Formal verdict on the Mac set |
| after Mac renders (review) | T2: the 4 records that stay in the 1st century were unlabelled (label threshold n >= 20) | Completion fix before any verdict (rule allows the element): label "1st century: N remain" added |
| after Mac renders (review) | T2 subtitle "4 belong there" implies historical authenticity (C2); W2a/W2b subtitle said "approved" for the traditional list | Wording fixed before any verdict: "4 keep a 1st-century date"; "traditionally approved" |
| after Mac renders | Tie-break counting convention: every whitespace-separated token in the panel's text layers, numbers and tick labels included, computed by the script for all renders | Clarification of the declared rule's words, logged by actual timing (set after renders were seen); same convention for every render |

| Render | C1 (Steven) | C2 | C3 | C4 | C5 | C6 | M | Panel words | Verdict |
|---|---|---|---|---|---|---|---|---|---|
| W2a | | | | | | | | 55 (exact) | |
| W2b | | | FAIL (review) | FAIL (review) | | | | 58 | |
| S3 | | | | | | | | 15 (exact) | |
| T2 | | | | | | | | Mac count pending | |

## 14. Step 5 decision -- post-render editorial override (Steven, 2026-11-30)

| Render | C1 (Steven) | C2 | C3 | C4 | C5 | C6 | M | Panel words | Rule outcome | Disposition |
|---|---|---|---|---|---|---|---|---|---|---|
| W2a | PASS (first choice) | PASS | PASS | PASS | PASS | PASS (diagonal survives; cell text small) | PASS (empty cells labelled "not in this dataset") | 55 | Passes; loses the tie-break | SELECTED by editorial override |
| W2b | PASS (second) | PASS | FAIL | FAIL | PASS | -- | PASS | 58 | Fails C3, C4 | ELIMINATED |
| S3 | not failed | PASS | PASS | PASS | PASS | PASS | PASS | 15 | Wins the declared tie-break | NOT SELECTED -- defensible alternative |
| T2 | not failed | PASS (after wording fix) | PASS | PASS | PASS | PASS | PASS | Mac count | Passes | NOT SELECTED -- retained for BTV |
| S4 | -- | -- | -- | -- | -- | -- | -- | -- | Eliminated at Step 4 (integration condition ii) | BTV |

| Item | Record |
|---|---|
| Rule as frozen | Unchanged. Under it, S3 wins the tie-break; W2a did NOT win the rule |
| Override | W2a selected after renders were seen. Reason (Steven): its question -- why the dataset cannot support a comparable approval rate across 1900 -- is the one worth publishing; negative space is the mechanism |
| What the override does not do | No criterion failure is claimed for S3 or T2; criteria, results and word counts are preserved as computed |
| Lesson for Step 10 (watchlist candidate) | The minimum-word tie-break compares geometries for the SAME finding; across different findings it measures explanatory demand, not economy. Separate "which finding" from "which geometry". No workflow change before Step 11 |
