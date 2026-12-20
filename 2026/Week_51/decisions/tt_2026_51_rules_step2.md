# TT 2026 W51 — Step 2 Evidence Scorecard: rules declared before the checks
Declared: 2026-12-20, before any Step 2 check ran. Already seen at the time:
the Phase 0 exploratory pass (national totals, 2012-14 vs 2022-24 unit
differences, Norfolk/Hampshire series, lockdown counts, y/y Spearman 0.89-0.93,
Wales top contributors).

## Populations
- NATIONAL: Table 1a overall totals (all rows incl. Unknown, Rutland inside
  Leicestershire 2012-14). 2012-14 mean 997; 2022-24 mean 1,419.
- COMPARISON (area-level): Tables 1b-1d units, EXCLUDING the two "Unknown"
  rows (not a geography), HARMONIZED: Leicestershire+Rutland -> one unit;
  Gloucestershire+Somerset -> one unit. Sensitivity: the same with the two
  harmonized units dropped (EXCLUDED variant).
- Windows: primary 2012-14 mean vs 2022-24 mean. Sensitivity: 2012-13 vs
  2023-24; 2012-14 vs 2021-23; 2013-15 vs 2022-24; 2012-14 vs 2023-25 (2025
  provisional).
- Benchmark ratio R = comparison-population late / base (recomputed per
  variant). Expected late for a unit = base x R. Excess = late - expected.

## Falsification rows (pass/fail, never weights)
F0  INSTRUMENT BASE RATE (first row, applies to all). Simulate 10,000 worlds
    where every unit grows exactly at R with Poisson noise on 3-year sums.
    Record how many units per world fall outside their own two-sided 95%
    band ("movers by chance") and the null y/y Spearman under fixed means.
    A candidate's statistic must clear this null; otherwise it is the
    instrument, not a finding.
F1  GROWTH IS BROAD (claim: the national rise came from many units, not the
    leader). PASS if all hold in the primary window AND every sensitivity
    window: (a) top-5 contributors < 50% of net growth; (b) >= 2/3 of units
    with base >= 5/yr rose; (c) both still hold with the largest contributor
    removed. FAIL if top-5 >= 70% in any window. Between = "mixed", worded
    as mixed.
F2  LEADER LAGGED (claim: Norfolk grew less than the benchmark). PASS if
    Norfolk's late/base sits below R and its Poisson 95% upper bound on the
    3-yr sum is below base x R, in every window, both harmonization variants.
    Report the whole 2012-2024 series regardless.
F3  HAMPSHIRE IS DISTINCTIVE (claim: Hampshire's rise exceeds what the
    benchmark and noise allow, more than any comparable unit). PASS if
    (a) Hampshire excess z > 3 against Poisson in every window, (b) its ratio
    is the highest among units with base >= 20/yr in every window, (c) it
    is outside the F0 chance band. Mechanism (recording/FLO practice) is
    UNVERIFIED unless a source documents it; an unverified mechanism never
    reaches copy.
F4  WALES OUTGREW (claim: Wales grew faster than England). Benchmarks must
    match baseline counts, since small bases make ratios volatile:
    (i) base-matched random groups: groups of English units drawn at random
        (any size) accepted only when the group base is within +/-20% of
        Wales's base; 10,000 accepted groups; share with pooled ratio >=
        Wales's ratio;
    (ii) single English units with base within +/-50% of Wales's base.
    Group size cannot be matched at the same time as base (22 Welsh
    authorities hold the base of ~1 mid-sized English county); disclose it.
    PASS if share in (i) < 2.5% in every window AND Wales without its
    largest contributor still exceeds the England ratio.
F5  RANKS STABLE (possible invariant). Fixed cohort: harmonized units with
    values in all 13 years 2012-2024, Unknown excluded; tied ranks averaged
    (Spearman) and Kendall tau-b reported. PASS as a FINDING only if
    observed y/y rho is clearly ABOVE the F0 fixed-means null (mean rho
    beyond the null's 97.5th percentile). If it sits inside the null it is
    unit-size heterogeneity: Constraint/Disclosure, not a candidate.
F6  DISTINCTNESS. Growth-broad, Hampshire and rank stability are separate
    findings only if each can be stated in a sentence the others don't
    imply. Tests: share of net growth from Hampshire alone; does F1 hold
    without Hampshire (=F1c); correlation of base with log ratio (are small
    units growing faster, which would make "broad" a regression artifact?).
    Overlap -> merge, recorded.

## Scorecard criteria (pass/fail per candidate)
S1 survives its falsification rows; S2 effect a reader feels (ratio gap vs R
>= 0.3 or a share change >= 3 points); S3 not already stated by the source
release (Norfolk/Hampshire as top county IS stated -> context only); S4 no
Phase 0 constraint kills it; S5 a question the data can answer (pattern,
not cause). KEEP = all pass; KILL = S1 or S4 fails; MERGE per F6.

## AMENDMENT 1 — 2026-12-20, logged after Step 2 and Step 2b ran (Steven's instruction)
F4 as declared used the base-matched random-group share (< 2.5% in every
window) as a PASS/FAIL criterion, and B was scored PASS under that rule at
Step 2. After Step 2b, Steven reclassified every Poisson diagnostic and
matched-group simulation as EXPLORATORY evidence, not proof of significance.
Effect: the Step 2 verdict stays on record with the rule it was judged under;
it is not backdated. From this amendment on, B rests on the descriptive
parts of F4 alone: Wales ratio > England ratio in all five windows (2.49-3.24
v 1.23-1.51) and still above it without Powys (2.16-2.84). The simulation
(0.00-1.61% of groups) may be described as exploratory context and can't
license "unusual", "significant" or "beyond chance" in copy.

## NOTE — East of England observation (logged exploratory, no further test cycle)
Seen after Step 2b's R3 failed: East of England below the national ratio
without Norfolk, and without Norfolk+Essex; all six counties below R in the
primary window; share 31.3% -> 22.7% (2012-14 v 2022-24), with a trough of
19.8% in 2022 and partial recovery to 25.2% in 2024. Status: possible
supporting evidence for Candidate A; never a separate claim; no new
regional hypothesis is opened (Steven, 2026-12-20).
