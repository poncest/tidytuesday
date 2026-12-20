# TT 2026 W51 — Candidate R (regional redistribution): rules declared before the regional analysis
Declared 2026-12-20, AFTER Step 2 results: EXPLORATORY, POST-RESULT candidate.
Already seen when declaring: county-level ratios for units with base >= 20
(eastern counties below benchmark, Hampshire/Wiltshire/Oxfordshire above);
Table 2 row labels and year headers only, no Table 2 values.
Because the hypothesis came from the county results, a pass licenses
exploratory wording ("reported finds have shifted toward..."), never a
confirmatory claim, and its numbers can't be used to judge Candidate A.

## Hypothesis
H-R: the share of reported finds coming from the East of England fell, and the
share from the South East + South West rose, between 2012-14 and 2022-24.

## Data
- Region totals: Table 2, England's nine official regions + Unknown;
  Wales and Northern Ireland as country rows.
- County -> region membership (needed only for leave-largest-out): a generator
  of the standard ONS regions for the Table 1b units; every assignment is
  written out. GATE G0: county sums must reproduce Table 2 for every
  region-year (Note 4 says regions are derived from Table 1b). If G0 fails,
  R3 is not run and the failure is reported.
- Benchmark R = national (Table 1a) late/base for each window. Unknown is
  excluded from shares-by-region denominators only as a sensitivity check.
- Windows: the five Step 2 windows (primary 12-14 v 22-24; 2025 is
  provisional, sensitivity only).

## Falsification (pass/fail)
R1 DIRECTION: East of England ratio < R AND South East+South West combined
   ratio > R, in every window.
R2 MAGNITUDE: primary window, East of England share change <= -3.0 points
   AND SE+SW share change >= +3.0 points (window-mean shares of the national
   total); same signs in every window.
R3 NOT ONE COUNTY: East of England ratio still < R without Norfolk, and SE+SW
   still > R without Hampshire (largest contributor), every window.
R4 NOT JUST STARTING SIZE: East of England counties v non-EoE English counties
   with base within +/-50% of each EoE county's base: the EoE county's ratio
   sits below the median of its matched counties for a majority of EoE
   counties with base >= 5. Exploratory.
R5 EXPLORATORY SCALE (never proof): (a) Poisson z on the region's window sum
   against base x R; (b) random groups of non-EoE English counties whose
   combined base is within +/-20% of EoE's base: share with ratio <= EoE's.
   Reported, not used as a gate (Step 2 F0 showed Poisson is overdispersed).

Outcome: R1+R2+R3 pass -> KEEP as exploratory regional finding; R1 or R2 fails
-> KILL; R3 fails -> it is a county finding (stays in A), not a regional one.

## Distinctness from A (decided by R3's East-without-Norfolk result)
- If EoE without Norfolk is still below R AND SE+SW without Hampshire is above
  R: the pattern is regional; R absorbs A, and Norfolk/Hampshire become the
  largest members of a regional shift.
- If either fails: A stays a county story; R is not distinct.
