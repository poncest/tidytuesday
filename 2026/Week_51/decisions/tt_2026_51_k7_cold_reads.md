# TT 2026 W51 — K7 cold reads (AI-assisted, formative; NOT human-reader validation)
Run 2026-12-20. Three fresh general-purpose agents, one per composition, each
given only one full-size PNG (render 2) at a neutral path, the takeaway prompt,
then Q1-Q3. No preceding analysis, no expected answers. Responses verbatim.

## S1 (/tmp/k7_s1/chart.png) — agent a12d47ff643044db0
TAKEAWAY: Norfolk's reported treasure finds fell for much of the decade and then recovered to about 138 in 2024. That is still well below the 179 it would have reached if it had grown at the national rate. Nationally, reported finds rose 42% between 2012-14 and 2022-24.
Q1. No. From about 2017 Norfolk's line stays below the dashed national-rate line, and by 2024 the gap is about 138 versus 179.
Q2. The dashed line is a what-if: the number of finds Norfolk would have reported each year if it had grown at the national rate. In 2024 that would have been 179.
Q3. The chart can't answer this. It shows only Norfolk and a hypothetical line for Norfolk, with no breakdown for other areas. We can infer that Norfolk was not the main driver, because it grew more slowly than the national figure. But the chart doesn't show which areas the extra finds came from.
(Diagnostic note for the caller, not part of the reader answers: the subtitle compares 3-year averages, 2012-14 with 2022-24, but the lines are plotted year by year. A reader could mistake the 179 and 138 labels for period averages, or the 42% for a 2012-to-2024 change.)

## S2 (/tmp/k7_s2/chart.png) — agent ad24387314d03d895
TAKEAWAY: Treasure finds went up by 42% overall in England, Wales and Northern Ireland between 2012-14 and 2022-24. Norfolk is the biggest area by a wide margin, but it sits well below the national-rate line, so it grew more slowly than the country as a whole. Other areas are spread evenly, 20 above the line and 20 below.
Q1: No. Norfolk went from about 120 to about 115 finds a year, which is roughly flat or slightly down. The national-rate line would have put it at about 170, so it sits well below.
Q2: The dashed line shows where an area would land if it grew at the national rate (×1.42). Areas above it grew faster than the nation and areas below it grew more slowly.
Q3: The chart can't fully answer this. Its own note says a dot's position shows growth relative to the nation, not each area's share of the rise. Still, Norfolk's count barely changed, so the extra finds must have come from other areas. Examples are Hampshire (about 35 → 95), Wiltshire and Swindon (about 32 → 75) and several other large and small areas above the line. The chart doesn't add up each area's contribution.

## S12 (/tmp/k7_s12/chart.png) — agent afbc28bab4ff9222c
TAKEAWAY: Treasure finds across England, Wales and Northern Ireland rose by about 42% between 2012-14 and 2022-24. Norfolk, the biggest area, grew much more slowly: it reported 138 finds in 2024, against the 179 it would have reported if it had grown at the national rate. Many smaller areas grew faster than the national rate.
Q1. No. Norfolk's line (138 in 2024) stays below the dashed line for growth at the national rate (179). In panel 2, Norfolk's dot sits clearly below the x1.42 line.
Q2. In panel 1, the dashed line shows where Norfolk would have been each year if its finds had grown at the national rate, ending at 179. In panel 2, the dashed diagonal marks areas that grew at the national rate (x1.42): dots above it grew faster, and dots below it grew more slowly.
Q3. The chart doesn't fully answer this. Norfolk clearly grew less than the national rate, so it didn't drive the rise in proportion to its size. That suggests most of the extra finds came from other areas. But the chart says itself that the dot positions show growth relative to the nation, not each area's share of the rise. I can't tell from the image which areas contributed most of the extra finds.
