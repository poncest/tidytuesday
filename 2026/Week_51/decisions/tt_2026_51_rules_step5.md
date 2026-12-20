# TT 2026 W51 — Step 5 cheap-render decision rules (PROPOSED, awaiting Steven's approval)
Drafted 2026-12-20, before any render exists. Already seen: Step 2/2b
results, the board readout, the Norfolk-excluded benchmark, the yearly band
values and the S2 dependence check (printed in the session).

## Compositions
- S1  Norfolk 2012-2024 annual counts + counterfactual line "if Norfolk had
      grown at the national rate" (Norfolk 2012-14 mean x national index).
- S2  Every area with 2012-14 base >= 5 (n = 40): x = 2012-14 mean, y =
      2022-24 mean, log-log, one labelled diagonal y = R x (R = 1.42).
      Late-v-base replaces a ratio axis: no axis shares a component.
- S12 Progressive reveal: S1 (setup) then S2 (payoff), Norfolk highlighted
      in both with the same accent.

## Fixed for all renders (scaffold, identical across renders)
Same canvas, margins, theme stand-in, label method (annotate, no repel),
export method; 2025 not plotted (caption: provisional 118); Unknown rows
excluded; Leics+Rutland and Glos+Somerset merged; 400 px thumbnails are the
full composition downscaled and are diagnostics only.

## Pass/fail criteria (never weighted)
K1 BENCHMARK LABELLED AT THE MARK: S1's line says it is a counterfactual at
   the national rate, not a forecast; S2's diagonal says "grew at the national
   rate", so it can't read as a fitted line.
K2 FULL SERIES WHERE IT CHANGES THE READING: S1 shows all 13 years; Norfolk's
   2024 high (138) is visible and not hidden by the frame.
K3 STARTING SIZE VISIBLE AND THE CUT STATED: S2 shows base on x; "areas with
   at least 5 a year in 2012-14 (40 of 66 with any finds; 93.7% of 2022-24
   finds)" sits at the panel, not only in the caption.
K4 NO SHARED-COMPONENT AXIS: no growth-ratio axis plotted against starting
   size. (The ratio-v-base correlation of -0.26 falls to -0.06 when x comes
   from independent years: mostly regression to the mean.)
K5 MISREADING TABLE: none of these reads is invited by the render:
   (a) counterfactual line = forecast or target; (b) Norfolk declined;
   (c) diagonal = regression or trend fit; (d) small areas far from the line =
   "performance" (small-base noise); (e) log axes read as linear;
   (f) "most areas beat the national rate" (it's 20 above, 20 below);
   (g) reported finds = treasure present or detecting effort.
K6 LABEL RULE: at most 5 named areas in S2, chosen as the top 5 by absolute
   excess (late - base x R): currently Norfolk, Hampshire, Wiltshire and
   Swindon, Shropshire, Suffolk. No hand-picked additions.
K7 FIRST-READ COMPREHENSION (full-size PNG, cold reader who has seen nothing
   else; Steven and/or a fresh AI session, formative only):
   Q1 "Did Norfolk keep pace with the national rise?" -> no (all comps);
   Q2 "What does the dashed line show?" -> growth at the national rate
      (all comps);
   Q3 "Did the extra finds come mainly from Norfolk, or from other areas?"
      -> other areas, several of them (S2 and S12 from marks; S1 may
      answer it only from text, which is recorded as text-carried).
   A composition passes K7 on the questions its headline relies on.

## Outcome regions
- Scaffold defect (fixable the same way in every render, e.g. clipped
  label): fix once across all, re-render, log by timing. Encoding failure
  (K1-K6 failed by the geometry itself): the verdict stands.
- None passes: change the task and declare fresh criteria; never loosen these.
- One passes: it wins.
- More than one passes: NO fewest-decoding-elements tie-break across these
  three, because they show different evidence. Decide in this order:
  1. Headline beats: the chosen answer headline's every beat must be carried
     by MARKS. If the headline names where the rise came from, S1 alone is
     ineligible (it would carry that beat only in text).
  2. Among compositions carrying every beat in marks: higher K7 score.
  3. Only if still tied AND the evidence shown is identical: fewest decoding
     elements.
  Any override of this order is logged by timing with the rule's result kept.

## Sensitivity printed beside the renders (not criteria)
Norfolk-excluded benchmark R = 1.48 (expected Norfolk 172 v 114 actual);
the national-rate line drawn with Norfolk included (1.42) is the conservative
choice and stays the default.

## AMENDMENT A — 2026-12-20, Steven's approval with refinements, BEFORE any render
1. Headline for all three: "Reported treasure finds rose by 42%, but Norfolk
   didn't keep pace." Periods (2012-14 average v 2022-24 average) and coverage
   (England, Wales and Northern Ireland) are stated on the image.
2. 2025 excluded from every hero render; sensitivity and website context only.
3. Criteria by composition (N/A never counts as a failure):
      K1 S1 line, S2 diagonal, S12 both | K2 S1, S12 | K3 S2, S12 |
      K4 S2, S12 | K5 all (items (a)(b)(g) S1; (c)-(g) S2; all S12) |
      K6 S2, S12 | K7 all
4. K7 threshold: PASS = Q1 and Q2 both correct. Q3 is scored separately as
   explanatory value and does not decide pass/fail.
5. S2 shows each area's growth RELATIVE to the national rate (position v the
   diagonal), not its absolute contribution to the national rise; the panel
   says so.
6. Denominators and label rule verified before rendering (printed in session).
7. Scaffold and outcome rules unchanged.

## RENDER LOG — 2026-12-20
Render 1 (all three): two scaffold defects, fixed identically in all three
before any verdict: (1) caption clipped at the right edge of S12 -> caption
wrapped onto two lines in every render; (2) S2 decoding cue ran into the
diagonal in S12's narrower panel -> cue wrapped to five shorter lines in S2
and S12. Render 2 = the renders judged. Data, encodings, labels unchanged.
Remaining minor scaffold note (not a criterion): "Wiltshire and Swindon"
label touches a neighbouring dot in S12.

## STEP 5 RESULT AND SELECTION — 2026-12-20
Declared result: K1-K7 PASS for S1, S2 and S12; tie-break steps 1-2 tied,
step 3 not applicable (unequal evidence). The rule did not decide.
EDITORIAL OVERRIDE (Steven, logged after the cold reads): S1 selected as hero.
Reason: carries the one-beat headline directly with the lowest decoding
effort; its identified misreading (annual counts v three-year averages) is
fixable in copy/annotation. Rule's result kept on record: three-way tie.
S2 retained as an optional supporting exhibit; S12 not advanced.
Approved for the build: national benchmark R = 1.4233 everywhere; subtitle
distinguishes yearly counts from three-year averages; "Every area" removed;
national denominator for coverage (93.5%); Unknown rows in the national total,
not plotted (caption). To evaluate in the build: annotation of Norfolk's two
period averages (116 -> 114).
